use std::error::Error;
use std::fs::{self, File};
use std::io;
use std::path::{Path, PathBuf};
use std::process::Command;
use std::sync::mpsc::{self, Receiver, Sender};
use std::thread;
use std::time::{Duration, Instant, SystemTime};

pub struct AgdaReport {
    pub duration: Duration,
    /// The error is the stderr of agda-annotate.
    pub result: Result<(), String>,
}

/// The Agda sources with their modification times.
type AgdaStamps = Vec<(String, Option<SystemTime>)>;

fn agda_stamps(root: &Path, sources: &[String]) -> AgdaStamps {
    let agda_sources = sources.iter().filter(|source| is_agda_source(source));
    agda_sources
        .map(|source| {
            let modified = fs::metadata(root.join(source)).and_then(|file| file.modified());
            (source.clone(), modified.ok())
        })
        .collect()
}

pub fn is_agda_source(source: &str) -> bool {
    source.ends_with(".lagda.typ")
}

/// Typecheck Agda sources and then write `agda-annotations.json` and `types/`
/// into `workspace`.
pub fn annotate(
    root: &Path,
    workspace: &Path,
    sources: &[String],
) -> Result<AgdaReport, Box<dyn Error>> {
    let agda_sources = sources.iter().filter(|source| is_agda_source(source));

    // Agda does not write its interface files atomically, so a build and a
    // watch must not run `agda-annotate` at the same time.
    let lock = File::create(root.join("build/agda.lock"))?;
    lock.lock()?;

    let start = Instant::now();
    let output = Command::new("agda-annotate")
        .arg("-o")
        .arg(workspace)
        .args(agda_sources)
        .current_dir(root)
        .output()
        .map_err(|error| format!("agda-annotate: {error}"))?;
    Ok(AgdaReport {
        duration: start.elapsed(),
        result: if output.status.success() {
            Ok(())
        } else {
            Err(String::from_utf8_lossy(&output.stderr).into_owned())
        },
    })
}

type AgdaRun = (AgdaStamps, Result<AgdaReport, String>);

pub struct AgdaAnnotator {
    root: PathBuf,
    workspace: PathBuf,
    sender: Sender<AgdaRun>,
    finished: Receiver<AgdaRun>,
    running: bool,
    /// The Agda sources of the last used run. (It is possible for a a given run
    /// to be superseded by the next one because something was edited while it
    /// was running. We avoid killing in-progress agda-annotate runs because
    /// Agda doesn't write the interface files atomically.)
    last_accepted: Option<AgdaStamps>,
    /// Whether `workspace` has the Agda annotations of the `last_accepted` run.
    installed: bool,
}

impl AgdaAnnotator {
    pub fn new(root: &Path, workspace: &Path) -> io::Result<Self> {
        let (sender, finished) = mpsc::channel();
        let annotator = Self {
            root: root.to_path_buf(),
            workspace: workspace.to_path_buf(),
            sender,
            finished,
            running: false,
            last_accepted: None,
            installed: false,
        };
        annotator.clear()?;
        fs::write(annotator.signal(), "")?;
        Ok(annotator)
    }

    /// Hack: `Watcher::wait` can only be woken by a change to a watched file,
    /// so we write to this file when a run has finished and it to the list of
    /// paths watched by the watcher.
    pub fn signal(&self) -> PathBuf {
        self.workspace.join("agda.done")
    }

    /// Take in a run that has finished, drop Agda annotations that no longer
    /// fit the sources, and start a run if the Agda sources have changed.
    /// Return the report of a run that has just finished.
    pub fn update(&mut self, sources: &[String]) -> Result<Option<AgdaReport>, Box<dyn Error>> {
        let stamps = agda_stamps(&self.root, sources);
        let mut finished = None;
        if let Ok((ran, result)) = self.finished.try_recv() {
            let report = result?;
            self.running = false;
            if ran == stamps {
                if report.result.is_ok() {
                    self.install()?;
                } else {
                    self.clear()?;
                }
                self.installed = report.result.is_ok();
                self.last_accepted = Some(ran);
            }
            finished = Some(report);
        }

        // Until the next run finishes, we let the Typst template reuse Agda
        // annotations from the one most recently `install`ed.

        // The template panics on Agda annotations for a module that does not
        // correspond to a node, so here old annotations must not be reused when
        // an Agda source is added or removed.
        let same_sources = self.last_accepted.as_ref().is_some_and(|accepted| {
            let accepted = accepted.iter().map(|(path, _)| path);
            accepted.eq(stamps.iter().map(|(path, _)| path))
        });
        if self.installed && !same_sources {
            self.clear()?;
            self.installed = false;
        }

        if !self.running && self.last_accepted.as_ref() != Some(&stamps) {
            self.start(stamps, sources)?;
        }
        Ok(finished)
    }

    fn start(&mut self, stamps: AgdaStamps, sources: &[String]) -> io::Result<()> {
        let staging = self.workspace.join("agda");
        if staging.exists() {
            fs::remove_dir_all(&staging)?;
        }
        fs::create_dir(&staging)?;
        let root = self.root.clone();
        let sources = sources.to_vec();
        let signal = self.signal();
        let sender = self.sender.clone();
        thread::spawn(move || {
            let result = annotate(&root, &staging, &sources).map_err(|error| error.to_string());
            // Nothing can be done here if the watch loop is gone or the write
            // fails.
            let _ = sender.send((stamps, result));
            let _ = fs::write(signal, "done");
        });
        self.running = true;
        Ok(())
    }

    fn install(&self) -> io::Result<()> {
        fs::rename(
            self.workspace.join("agda/agda-annotations.json"),
            self.workspace.join("agda-annotations.json"),
        )?;
        let types = self.workspace.join("types");
        if types.exists() {
            fs::remove_dir_all(&types)?;
        }
        fs::rename(self.workspace.join("agda/types"), types)
    }

    fn clear(&self) -> io::Result<()> {
        fs::write(self.workspace.join("agda-annotations.json"), "{}")?;
        let types = self.workspace.join("types");
        if types.exists() {
            fs::remove_dir_all(types)?;
        }
        Ok(())
    }
}

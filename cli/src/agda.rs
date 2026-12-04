use std::error::Error;
use std::fs::{self, File};
use std::path::Path;
use std::process::Command;
use std::time::{Duration, Instant, SystemTime};

pub struct AgdaReport {
    pub duration: Duration,
    /// The error is the stderr of agda-annotate.
    pub result: Result<(), String>,
}

pub fn agda_stamps(root: &Path, sources: &[String]) -> Vec<(String, Option<SystemTime>)> {
    let agda_sources = sources.iter().filter(|source| is_agda_source(source));
    agda_sources
        .map(|source| {
            let modified = fs::metadata(root.join(source)).and_then(|file| file.modified());
            (source.clone(), modified.ok())
        })
        .collect()
}

fn is_agda_source(source: &str) -> bool {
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

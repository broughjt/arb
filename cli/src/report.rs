use std::io::{self, Write};
use std::time::Duration;

use crate::agda::AgdaReport;
use crate::build::BuildReport;
use crate::compile::TypstReport;
use crate::search::SearchReport;
use crate::watch::WatchReport;

impl BuildReport {
    pub fn render(&self, writer: &mut impl Write) -> io::Result<()> {
        self.agda.render(writer)?;
        if let Some(typst) = &self.typst {
            typst.render(writer)?;
        }
        if let Some(search) = &self.search {
            search.render(writer)?;
        }
        Ok(())
    }
}

impl WatchReport {
    pub fn render(&self, writer: &mut impl Write) -> io::Result<()> {
        writeln!(writer, "serving http://{}", self.address)?;
        if let Some(agda) = &self.agda {
            agda.render(writer)?;
        }
        self.typst.render(writer)?;
        if let Some(search) = &self.search {
            search.render(writer)?;
        }
        Ok(())
    }
}

impl SearchReport {
    fn render(&self, writer: &mut impl Write) -> io::Result<()> {
        let summary = format!("{} pages", self.pages);
        render_step(writer, "pagefind", self.duration, &summary)
    }
}

impl TypstReport {
    fn render(&self, writer: &mut impl Write) -> io::Result<()> {
        let summary = match &self.result {
            Ok(files) => format!("{files} files"),
            Err(()) => "failed".into(),
        };
        render_step(writer, "typst", self.duration, &summary)?;
        write!(writer, "{}", self.diagnostics)
    }
}

impl AgdaReport {
    fn render(&self, writer: &mut impl Write) -> io::Result<()> {
        match &self.result {
            Ok(()) => render_step(writer, "agda-annotate", self.duration, ""),
            Err(error) => {
                render_step(writer, "agda-annotate", self.duration, "failed")?;
                write!(writer, "{error}")
            }
        }
    }
}

fn render_step(
    writer: &mut impl Write,
    program: &str,
    duration: Duration,
    summary: &str,
) -> io::Result<()> {
    writeln!(
        writer,
        "{program:<14} {:>5.1} s  {summary}",
        duration.as_secs_f64()
    )
}

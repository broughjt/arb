use std::io::{self, Write};
use std::time::Duration;

use crate::agda::AgdaReport;
use crate::build::BuildReport;

impl BuildReport {
    pub fn render(&self, writer: &mut impl Write) -> io::Result<()> {
        self.agda.render(writer)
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

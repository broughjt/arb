use std::io::{self, Write};
use std::time::Duration;

use crate::agda::AgdaReport;
use crate::build::BuildReport;
use crate::check::CheckReport;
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

impl CheckReport {
    /// Write one line per problem of the shape `path:line:column: message`,
    /// with the line and column left out when the problem has none, sorted by
    /// position.
    pub fn render(&self, writer: &mut impl Write) -> io::Result<()> {
        let mut problems: Vec<(&str, Option<usize>, Option<usize>, String)> = Vec::new();
        for path in &self.broken {
            problems.push((path, None, None, "syntax error".into()));
        }
        for duplicate in &self.duplicate_ids {
            for (position, definition) in duplicate.definitions.iter().enumerate() {
                let others = duplicate.definitions.iter().enumerate();
                let others: Vec<String> = others
                    .filter(|(other, _)| *other != position)
                    .map(|(_, other)| format!("{}:{}", other.path, other.line))
                    .collect();
                let message = format!(
                    "duplicate ID {}, also at {}",
                    duplicate.id,
                    others.join(", ")
                );
                problems.push((&definition.path, Some(definition.line), None, message));
            }
        }
        for link in &self.dangling_links {
            let message = format!("link to {}, which is no node", link.target);
            problems.push((&link.path, Some(link.line), Some(link.column), message));
        }
        for transclusion in &self.dangling_transclusions {
            let message = format!("transclusion of {}, which is no node", transclusion.target);
            let (line, column) = (transclusion.line, transclusion.column);
            problems.push((&transclusion.path, Some(line), Some(column), message));
        }
        for node in &self.dangling_supersedes {
            let (id, supersedes) = (&node.id, &node.supersedes);
            let message = format!("node {id} supersedes {supersedes}, which is no node");
            problems.push((&node.path, Some(node.line), None, message));
        }
        for link in &self.links_outside_nodes {
            let message = "link outside any node".into();
            problems.push((&link.path, Some(link.line), Some(link.column), message));
        }
        for transclusion in &self.transclusions_outside_nodes {
            let message = "transclusion outside any node".into();
            let (line, column) = (transclusion.line, transclusion.column);
            problems.push((&transclusion.path, Some(line), Some(column), message));
        }
        for path in &self.modules_without_node {
            problems.push((path, None, None, "no node of taxon module".into()));
        }
        for module in &self.modules_with_several_nodes {
            let message = format!("several module nodes: {}", module.ids.join(", "));
            problems.push((&module.path, None, None, message));
        }
        problems.sort();
        for (path, line, column, message) in problems {
            write!(writer, "{path}:")?;
            for number in [line, column].into_iter().flatten() {
                write!(writer, "{number}:")?;
            }
            writeln!(writer, " {message}")?;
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

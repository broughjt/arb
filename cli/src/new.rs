use std::env;
use std::error::Error;
use std::fmt::{self, Write as _};
use std::fs::{self, File};
use std::io::Write;
use std::path::Path;

use serde::Serialize;
use typst::foundations::Repr;
use typst::syntax::parse;

use crate::manifest::find_project_root;
use crate::nodes::compute_index;

// We are hardcoding the notes directory layouth here, but that is probably
// acceptable.
pub const NOTES: &str = "notes";
pub const BARB: &str = "subtrees/barb/source";

/// We hold a lock while creating a new node so that there are no concurrency
/// problems like allocating the same next ID twice. The lock file should not
/// ever be deleted (see `build`).
pub const LOCK: &str = "build/new.lock";

#[derive(Serialize)]
pub struct NewNode {
    pub id: String,
    pub path: String,
}

pub fn new_note(
    title: &str,
    taxon: Option<&str>,
    tags: &[String],
) -> Result<NewNode, Box<dyn Error>> {
    let directory = env::current_dir()?;
    let root = find_project_root(&directory)?;
    fs::create_dir_all(root.join("build"))?;
    let lock = File::create(root.join(LOCK))?;
    lock.lock()?;
    let id = compute_index()?.next_id()?;
    let path = format!("{NOTES}/{id}.typ");
    create_source(root, &path, &note_source(&id, title, taxon, tags)?)?;
    Ok(NewNode { id, path })
}

pub fn new_module(module: &str, tags: &[String], import: bool) -> Result<NewNode, Box<dyn Error>> {
    if !is_module_name(module) {
        return Err(format!("not a module name: {module}").into());
    }
    let directory = env::current_dir()?;
    let root = find_project_root(&directory)?;
    fs::create_dir_all(root.join("build"))?;
    let lock = File::create(root.join(LOCK))?;
    lock.lock()?;
    let id = compute_index()?.next_id()?;
    let path = format!("{BARB}/{}.lagda.typ", module.replace('.', "/"));
    let source = module_source(&id, module, tags, &[])?;
    if import {
        let barb = root.join(BARB).join("Barb.lagda.typ");
        let text = add_import(&fs::read_to_string(&barb)?, module)?;
        create_source(root, &path, &source)?;
        fs::write(barb, text)?;
    } else {
        create_source(root, &path, &source)?;
    }
    Ok(NewNode { id, path })
}

pub fn create_source(root: &Path, path: &str, source: &str) -> Result<(), Box<dyn Error>> {
    // Titles can contain syntax errors that would break further next ID
    // allocation, so check for that first.
    if parse(source).diagnosis().errors {
        return Err(format!("the new source would have a syntax error:\n{source}").into());
    }
    let file = root.join(path);
    if file.exists() {
        return Err(format!("{path} already exists").into());
    }
    if let Some(parent) = file.parent() {
        fs::create_dir_all(parent)?;
    }
    File::create_new(file)?.write_all(source.as_bytes())?;
    Ok(())
}

fn note_source(
    id: &str,
    title: &str,
    taxon: Option<&str>,
    tags: &[String],
) -> Result<String, fmt::Error> {
    let mut source =
        format!("#import \"@local/notes:0.1.0\": *\n\n#show: node.with(\"{id}\", [{title}]");
    if let Some(taxon) = taxon {
        write!(source, ", taxon: {}", taxon.repr())?;
    }
    if !tags.is_empty() {
        write!(source, ", tags: {}", tags_source(tags)?)?;
    }
    source.push_str(")\n\n");
    Ok(source)
}

/// The source of a module node whose Agda block has the lines `imports`.
pub fn module_source(
    id: &str,
    module: &str,
    tags: &[String],
    imports: &[&str],
) -> Result<String, fmt::Error> {
    let mut source = format!(
        r#"#import "@local/notes:0.1.0": *
#import "/hott.typ": *

#show: node.with(
  "{id}",
  [`{module}`],
  taxon: "module""#
    );
    if !tags.is_empty() {
        write!(source, ",\n  tags: {}", tags_source(tags)?)?;
    }
    write!(source, "\n)\n\n```agda\nmodule {module} where\n\n")?;
    for import in imports {
        writeln!(source, "{import}")?;
    }
    source.push_str("```\n");
    Ok(source)
}

fn tags_source(tags: &[String]) -> Result<String, fmt::Error> {
    let mut source = String::from("(");
    for tag in tags {
        // Typst needs the trailing comma for one element arrays.
        write!(source, "{}, ", tag.as_str().repr())?;
    }
    source.push(')');
    Ok(source)
}

pub fn add_import(text: &str, module: &str) -> Result<String, Box<dyn Error>> {
    // Super shitty code to read, yes, but what did you expect for code that was
    // going to comb through a previously hand maintained list of imports and
    // insert a new one?

    let mut lines: Vec<&str> = text.lines().collect();
    let imports: Vec<(usize, &str)> = lines
        .iter()
        .enumerate()
        .filter_map(|(index, line)| Some((index, line.strip_prefix("import ")?)))
        .collect();
    if imports.iter().any(|(_, other)| *other == module) {
        return Ok(text.to_string());
    }
    let position = imports.partition_point(|(_, other)| *other < module);
    let previous = position.checked_sub(1).map(|index| imports[index]);
    let next = imports.get(position).copied();

    let line = format!("import {module}");
    let in_group = |other: &str| import_group(other) == import_group(module);
    match (previous, next) {
        (Some((index, other)), _) if in_group(other) => lines.insert(index + 1, &line),
        (_, Some((index, other))) if in_group(other) => lines.insert(index, &line),
        // There is no blank line here, so these imports are grouped more
        // coarsely, as those of `Scratch` are.
        (Some((before, _)), Some((after, _))) if before + 1 == after => lines.insert(after, &line),
        (Some((index, _)), _) => drop(lines.splice(index + 1..index + 1, ["", &line])),
        (None, Some((index, _))) => drop(lines.splice(index..index, [line.as_str(), ""])),
        (None, None) => return Err("Barb.lagda.typ has no imports".into()),
    }
    Ok(lines.join("\n") + "\n")
}

/// The first two components of a module namespace (e.g. `Data.Sigma` for
/// `Data.Sigma.Properties.Map` or `Algebra` for `Algebra.Definitions`).
fn import_group(module: &str) -> Vec<&str> {
    let mut components: Vec<&str> = module.split('.').collect();
    components.pop();
    components.truncate(2);
    components
}

fn is_module_name(module: &str) -> bool {
    module.split('.').all(|component| {
        !component.is_empty() && !component.contains(|c: char| c.is_whitespace() || c == '/')
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn note_arguments_are_left_out_when_absent() {
        assert_eq!(
            note_source("0001", "A *title*", None, &[]).unwrap(),
            "#import \"@local/notes:0.1.0\": *\n\n#show: node.with(\"0001\", [A *title*])\n\n"
        );
    }

    #[test]
    fn note_arguments_are_typst_literals() {
        let source = note_source("0001", "Title", Some("a \"b\""), &["c".to_string()]).unwrap();
        assert!(source.contains(r#"[Title], taxon: "a \"b\"", tags: ("c", ))"#));
        let source =
            note_source("0001", "Title", None, &["c".to_string(), "d".to_string()]).unwrap();
        assert!(source.contains(r#"[Title], tags: ("c", "d", ))"#));
    }

    #[test]
    fn module_tags_follow_the_taxon() {
        let source = module_source("0001", "Data.Unit", &[], &[]).unwrap();
        assert!(source.contains("  taxon: \"module\"\n)\n"));
        let source = module_source("0001", "Data.Unit", &["a".to_string()], &[]).unwrap();
        assert!(source.contains("  taxon: \"module\",\n  tags: (\"a\", )\n)\n"));
    }

    #[test]
    fn module_names_have_nonempty_components() {
        assert!(is_module_name("Barb"));
        assert!(is_module_name("Data.Sigma.Core"));
        for name in [
            "",
            ".",
            "Data.",
            ".Data",
            "Data..Sigma",
            "Data/Sigma",
            "A B",
        ] {
            assert!(!is_module_name(name), "{name}");
        }
    }

    #[test]
    fn imports_are_added_in_order_and_grouped() {
        let text = "\
module Barb where

import Base.Path.Core
import Base.Path.Map

import Data.Unit.Core

import Scratch.Base.Path
import Scratch.Data.Unit
```
";
        let check = |module, old, new| {
            assert_eq!(add_import(text, module).unwrap(), text.replace(old, new));
        };
        check(
            "Base.Path.Definitions",
            "Path.Core\n",
            "Path.Core\nimport Base.Path.Definitions\n",
        );
        check(
            "Data.Unit.A",
            "import Data.Unit.Core",
            "import Data.Unit.A\nimport Data.Unit.Core",
        );
        check(
            "Data.Sum.Core",
            "Path.Map\n",
            "Path.Map\n\nimport Data.Sum.Core\n",
        );
        check(
            "Algebra.Core",
            "where\n\n",
            "where\n\nimport Algebra.Core\n\n",
        );
        check(
            "Scratch.Core",
            "import Scratch.Data",
            "import Scratch.Core\nimport Scratch.Data",
        );
        check("Data.Unit.Core", "", "");
        assert!(add_import("module Barb where\n", "Data.Unit.Core").is_err());
    }
}

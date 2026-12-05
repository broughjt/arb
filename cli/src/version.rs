use std::env;
use std::error::Error;
use std::fs::{self, File};
use std::ops::Range;
use std::path::Path;

use typst::foundations::Repr;
use typst::syntax::ast::{Arg, AstNode, FuncCall};
use typst::syntax::{LinkedNode, SyntaxKind, parse};

use crate::manifest::find_project_root;
use crate::new::{BARB, LOCK, NOTES, NewNode, add_import, create_source, module_source};
use crate::nodes::{Index, compute_index, positional_arguments, string_literal};

/// Create a node that supersedes the node `id`. Links to `id` are left alone.
pub fn version(id: &str) -> Result<NewNode, Box<dyn Error>> {
    let directory = env::current_dir()?;
    let root = find_project_root(&directory)?;
    fs::create_dir_all(root.join("build"))?;
    let lock = File::create(root.join(LOCK))?;
    lock.lock()?;
    let index = compute_index()?;
    let mut nodes = index.nodes.iter().filter(|node| node.id == id);
    let path = match (nodes.next(), nodes.next()) {
        (Some(node), None) => &node.path,
        (None, _) => return Err(format!("no node has the ID {id}").into()),
        (Some(_), Some(_)) => return Err(format!("several nodes have the ID {id}").into()),
    };
    let text = fs::read_to_string(root.join(path))?;
    let definition = find_definition(&text, id)
        .ok_or_else(|| format!("could not find the definition of {id} in {path}"))?;
    match (definition.is_subnode, barb_module(path)) {
        (false, _) if path.starts_with(&format!("{NOTES}/")) => {
            let new = index.next_id()?;
            let path = format!("{NOTES}/{new}.typ");
            create_source(root, &path, &versioned(&text, &definition, &new, id))?;
            Ok(NewNode { id: new, path })
        }
        (true, Some(module)) if !module.starts_with("Scratch.") => {
            let id = version_subnode(root, &index, path, &module, &text, &definition, id)?;
            let path = path.clone();
            Ok(NewNode { id, path })
        }
        _ => Err(format!("don't know how to version node {id} in {path}").into()),
    }
}

/// Move the subnode `old` to the `Scratch` mirror of its Barb module, which is
/// created and imported in `Barb.lagda.typ` if it does not exist, and put the
/// new version in its place.
fn version_subnode(
    root: &Path,
    index: &Index,
    path: &str,
    module: &str,
    text: &str,
    definition: &Definition,
    old: &str,
) -> Result<String, Box<dyn Error>> {
    let scratch_module = format!("Scratch.{module}");
    let scratch_file = root.join(format!("{BARB}/Scratch{}", &path[BARB.len()..]));
    let scratch_exists = scratch_file.exists();
    let mut ids = index.next_ids(if scratch_exists { 1 } else { 2 })?;
    let mut scratch = if scratch_exists {
        fs::read_to_string(&scratch_file)?
    } else {
        let is_open_import = |line: &&str| line.starts_with("open import ");
        let imports: Vec<&str> = text.lines().filter(is_open_import).collect();
        module_source(&ids[1], &scratch_module, &[], &imports)?
    };
    append_block(&mut scratch, &text[definition.call.clone()]);
    let new = ids.swap_remove(0);
    let live = versioned(text, definition, &new, old);
    if parse(&live).diagnosis().errors || parse(&scratch).diagnosis().errors {
        return Err(format!("versioning {old} would give a syntax error").into());
    }
    let barb = root.join(BARB).join("Barb.lagda.typ");
    let imports = add_import(&fs::read_to_string(&barb)?, &scratch_module)?;

    if let Some(parent) = scratch_file.parent() {
        fs::create_dir_all(parent)?;
    }
    fs::write(scratch_file, scratch)?;
    fs::write(barb, imports)?;
    fs::write(root.join(path), live)?;
    Ok(new)
}

/// The Agda module of a source under Barb (e.g. `Data.Unit.Core`).
fn barb_module(path: &str) -> Option<String> {
    let relative = path.strip_prefix(BARB)?.strip_prefix('/')?;
    Some(relative.strip_suffix(".lagda.typ")?.replace('/', "."))
}

/// Add `source` to the end of `text`, after a blank line.
fn append_block(text: &mut String, source: &str) {
    for _ in 0..2 {
        if !text.ends_with("\n\n") {
            text.push('\n');
        }
    }
    text.push_str(source);
    if !text.ends_with('\n') {
        text.push('\n');
    }
}

/// The `node.with` or `subnode` call that defines a node.
struct Definition {
    is_subnode: bool,
    /// The call, with its leading `#` if it has one.
    call: Range<usize>,
    /// The parenthesised arguments, without the content blocks after them.
    parentheses: Range<usize>,
    /// The arguments in the parentheses, except the ID and `supersedes`.
    arguments: Vec<Range<usize>>,
}

fn find_definition(text: &str, id: &str) -> Option<Definition> {
    find_definition_in(&LinkedNode::new(&parse(text)), text, id)
}

fn find_definition_in(syntax: &LinkedNode, text: &str, id: &str) -> Option<Definition> {
    let definition = syntax.get().cast::<FuncCall>().and_then(|call| {
        let is_subnode = match call.callee().to_untyped().full_text().as_str() {
            "node.with" => false,
            "subnode" => true,
            _ => return None,
        };
        if positional_arguments(call).next().and_then(string_literal)? != id {
            return None;
        }
        let arguments = syntax
            .children()
            .find(|child| child.kind() == SyntaxKind::Args)?;
        let mut parentheses = arguments.offset()..arguments.offset();
        let mut kept = Vec::new();
        let mut seen_id = false;
        for child in arguments.children() {
            match (child.kind(), child.get().cast::<Arg>()) {
                (SyntaxKind::RightParen, _) => {
                    parentheses.end = child.range().end;
                    break;
                }
                (kind, _) if kind.is_trivia() => {}
                (_, Some(Arg::Pos(_))) if !seen_id => seen_id = true,
                (_, Some(Arg::Named(named))) if named.name().as_str() == "supersedes" => {}
                (_, Some(_)) => kept.push(child.range()),
                (_, None) => {}
            }
        }
        let start = syntax.offset();
        let has_hash = text[..start].ends_with('#');
        Some(Definition {
            is_subnode,
            call: start - usize::from(has_hash)..syntax.range().end,
            parentheses,
            arguments: kept,
        })
    });
    definition.or_else(|| {
        let mut children = syntax.children();
        children.find_map(|child| find_definition_in(&child, text, id))
    })
}

/// The text with the arguments of the definition replaced by those of a node
/// `new` that supersedes `old`, one per line.
fn versioned(text: &str, definition: &Definition, new: &str, old: &str) -> String {
    let mut arguments = vec![new.repr().to_string()];
    let kept = definition.arguments.iter();
    arguments.extend(kept.map(|range| text[range.clone()].to_string()));
    arguments.push(format!("supersedes: {}", old.repr()));
    let Range { start, end } = definition.parentheses;
    format!(
        "{}(\n  {}\n){}",
        &text[..start],
        arguments.join(",\n  "),
        &text[end..]
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_version_keeps_the_other_arguments() {
        let text = "#import \"x\": *\n\n#show: node.with(\"0001\", [A $x$], taxon: \"t\",\n  \
                    supersedes: \"0000\", ..more,)\n\nBody #link-node(\"0001\")\n";
        let definition = find_definition(text, "0001").unwrap();
        assert!(!definition.is_subnode);
        assert_eq!(
            versioned(text, &definition, "0002", "0001"),
            "#import \"x\": *\n\n#show: node.with(\n  \"0002\",\n  [A $x$],\n  taxon: \"t\",\n  \
             ..more,\n  supersedes: \"0001\"\n)\n\nBody #link-node(\"0001\")\n"
        );
    }

    #[test]
    fn a_subnode_is_versioned_with_its_body() {
        let text = "#show: node.with(\"0001\", [A])\n\
                    #subnode(\"0002\", [B])[\n  #subnode(\"0003\", [C])[x][y]\n]\ntail\n";
        let outer = find_definition(text, "0002").unwrap();
        assert!(outer.is_subnode);
        assert_eq!(
            &text[outer.call.clone()],
            "#subnode(\"0002\", [B])[\n  #subnode(\"0003\", [C])[x][y]\n]"
        );
        let inner = find_definition(text, "0003").unwrap();
        assert_eq!(
            versioned(text, &inner, "0004", "0003"),
            text.replace(
                "(\"0003\", [C])",
                "(\n  \"0004\",\n  [C],\n  supersedes: \"0003\"\n)"
            )
        );
        assert!(find_definition(text, "0004").is_none());
    }

    #[test]
    fn blocks_are_appended_after_a_blank_line() {
        for start in ["```", "```\n", "```\n\n"] {
            let mut text = start.to_string();
            append_block(&mut text, "#subnode(\"0001\", [A])[]");
            assert_eq!(text, "```\n\n#subnode(\"0001\", [A])[]\n");
        }
    }

    #[test]
    fn barb_modules_are_named_by_their_path() {
        let module = barb_module("subtrees/barb/source/Data/Unit/Core.lagda.typ");
        assert_eq!(module.as_deref(), Some("Data.Unit.Core"));
        assert_eq!(barb_module("notes/0001.typ"), None);
        assert_eq!(barb_module("subtrees/barb/source/hott.typ"), None);
    }
}

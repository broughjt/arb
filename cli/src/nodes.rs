use std::env;
use std::error::Error;
use std::fs;

use serde::Serialize;
use typst::syntax::ast::{Arg, ArrayItem, AstNode, Expr, FuncCall};
use typst::syntax::{Lines, LinkedNode, parse};

use crate::manifest::{Manifest, find_project_root};

/// The highest four-digit base-36 ID, `zzzz`.
const MAX_ID: u32 = 36u32.pow(4) - 1;

// We leave out link and transclusion metadata, and we leave out citations
// entirely, even though arb-core represents them as links.

#[derive(Default, Serialize)]
pub struct Index {
    pub nodes: Vec<Node>,
    pub links: Vec<Edge>,
    pub transclusions: Vec<Edge>,
    /// The paths of sources with syntax errors
    pub broken: Vec<String>,
    #[serde(skip)]
    pub sources: Vec<String>,
}

#[derive(Serialize)]
pub struct Node {
    pub id: String,
    /// The Typst source of the title.
    pub title: String,
    pub taxon: String,
    pub tags: Vec<String>,
    pub supersedes: Option<String>,
    pub path: String,
    pub line: usize,
}

#[derive(Clone, Serialize)]
pub struct Edge {
    /// The innermost node containing the edge. The arb-core module rejects
    /// links or transclusions that lie outside the scope of a node, so if we
    /// discover one of those this is `None`.
    pub source: Option<String>,
    pub target: String,
    pub path: String,
    pub line: usize,
    pub column: usize,
}

pub fn compute_index() -> Result<Index, Box<dyn Error>> {
    let directory = env::current_dir()?;
    let root = find_project_root(&directory)?;
    let mut index = Index::default();
    let paths = Manifest::read(root)?.source_paths(root)?;
    for path in paths {
        let text = fs::read_to_string(root.join(&path))?;
        index.add_source(&path, &text);
    }
    Ok(index)
}

impl Index {
    /// The ID after the highest one in use.
    pub fn next_id(&self) -> Result<String, Box<dyn Error>> {
        let highest = self.highest_id()?;
        if highest == MAX_ID {
            return Err("no IDs are left".into());
        }
        Ok(format_id(highest + 1))
    }

    /// The `count` IDs after the highest one in use.
    pub fn next_ids(&self, count: u32) -> Result<Vec<String>, Box<dyn Error>> {
        let highest = self.highest_id()?;
        if count > MAX_ID - highest {
            return Err(format!("fewer than {count} IDs are left").into());
        }
        Ok((1..=count)
            .map(|offset| format_id(highest + offset))
            .collect())
    }

    /// The highest ID in use, or zero if there is none. This fails if a source
    /// has a syntax error, since that can hide the node with the highest ID.
    fn highest_id(&self) -> Result<u32, Box<dyn Error>> {
        if !self.broken.is_empty() {
            return Err(format!("syntax errors in {}", self.broken.join(", ")).into());
        }
        let ids = self.nodes.iter().filter_map(|node| parse_id(&node.id));
        Ok(ids.max().unwrap_or(0))
    }

    pub fn add_source(&mut self, path: &str, text: &str) {
        self.sources.push(path.to_string());
        let syntax = parse(text);
        if syntax.diagnosis().errors {
            self.broken.push(path.to_string());
        }
        let mut visitor = Visitor {
            index: self,
            path,
            lines: Lines::new(text),
            enclosing: None,
        };
        visitor.visit(&LinkedNode::new(&syntax));
    }
}

struct Visitor<'a> {
    index: &'a mut Index,
    path: &'a str,
    lines: Lines<&'a str>,
    /// The id of the innermost node around the current position.
    enclosing: Option<String>,
}

impl Visitor<'_> {
    fn visit(&mut self, syntax: &LinkedNode) {
        let Some(call) = syntax.get().cast::<FuncCall>() else {
            return self.visit_children(syntax);
        };
        let id = positional_arguments(call).next().and_then(string_literal);
        match (call.callee().to_untyped().full_text().as_str(), id) {
            // `#show: node.with(...)` encloses the rest of the file.
            ("node.with", Some(id)) => {
                self.add_node(syntax, call, &id);
                self.enclosing = Some(id);
                self.visit_children(syntax);
            }
            // As in arb-core, a subnode is a node and a transclusion into the
            // containing node.
            ("subnode", Some(id)) => {
                self.add_node(syntax, call, &id);
                let should_transclude_argument = named_argument(call, "should-transclude");
                let should_transclude =
                    !matches!(should_transclude_argument, Some(Expr::Bool(value)) if !value.get());
                if should_transclude {
                    let edge = self.edge(syntax, id.clone());
                    self.index.transclusions.push(edge);
                }
                let outer = self.enclosing.replace(id);
                self.visit_children(syntax);
                self.enclosing = outer;
            }
            ("transclude", Some(id)) => {
                let edge = self.edge(syntax, id);
                self.index.transclusions.push(edge);
            }
            ("link-node", Some(id)) => {
                let edge = self.edge(syntax, id);
                self.index.links.push(edge);
                self.visit_children(syntax);
            }
            ("link-nodes", _) => {
                for id in positional_arguments(call).filter_map(string_literal) {
                    let edge = self.edge(syntax, id);
                    self.index.links.push(edge);
                }
            }
            _ => self.visit_children(syntax),
        }
    }

    fn visit_children(&mut self, syntax: &LinkedNode) {
        for child in syntax.children() {
            self.visit(&child);
        }
    }

    fn add_node(&mut self, syntax: &LinkedNode, call: FuncCall, id: &str) {
        let tags = match named_argument(call, "tags") {
            Some(Expr::Array(tags)) => tags
                .items()
                .filter_map(|item| match item {
                    ArrayItem::Pos(tag) => string_literal(tag),
                    ArrayItem::Spread(_) => None,
                })
                .collect(),
            _ => Vec::new(),
        };
        self.index.nodes.push(Node {
            id: id.to_string(),
            title: positional_arguments(call)
                .nth(1)
                .map(title)
                .unwrap_or_default(),
            taxon: named_argument(call, "taxon")
                .and_then(string_literal)
                .unwrap_or("note".to_string()),
            tags,
            supersedes: named_argument(call, "supersedes").and_then(string_literal),
            path: self.path.to_string(),
            line: self.position(syntax).0,
        });
    }

    fn edge(&self, syntax: &LinkedNode, target: String) -> Edge {
        let (line, column) = self.position(syntax);
        Edge {
            source: self.enclosing.clone(),
            target,
            path: self.path.to_string(),
            line,
            column,
        }
    }

    fn position(&self, syntax: &LinkedNode) -> (usize, usize) {
        let position = self.lines.byte_to_line_column(syntax.offset());
        let (line, column) = position.expect("syntax starts inside its source");
        (line + 1, column + 1)
    }
}

/// Parse a four-digit base-36 ID. Other string IDs are valid, but should be
/// manually written by the user. We do not allocate those kinds of IDs in arb.
fn parse_id(id: &str) -> Option<u32> {
    // `from_str_radix` also accepts uppercase digits and a leading plus sign.
    let is_lowercase_digit = |byte: u8| byte.is_ascii_digit() || byte.is_ascii_lowercase();
    if id.len() == 4 && id.bytes().all(is_lowercase_digit) {
        u32::from_str_radix(id, 36).ok()
    } else {
        None
    }
}

fn format_id(number: u32) -> String {
    [36u32.pow(3), 36u32.pow(2), 36u32.pow(1), 36u32.pow(0)]
        .iter()
        .filter_map(|place| char::from_digit((number / place) % 36, 36))
        .collect()
}

pub fn positional_arguments(call: FuncCall) -> impl Iterator<Item = Expr> {
    call.args().items().filter_map(|argument| match argument {
        Arg::Pos(value) => Some(value),
        _ => None,
    })
}

fn named_argument<'a>(call: FuncCall<'a>, name: &str) -> Option<Expr<'a>> {
    call.args().items().find_map(|argument| match argument {
        Arg::Named(argument) if argument.name().as_str() == name => Some(argument.expr()),
        _ => None,
    })
}

pub fn string_literal(value: Expr) -> Option<String> {
    match value {
        Expr::Str(value) => Some(value.get().to_string()),
        _ => None,
    }
}

fn title(value: Expr) -> String {
    let text = value.to_untyped().full_text();
    let inner = text.strip_prefix('[').and_then(|t| t.strip_suffix(']'));
    let words: Vec<&str> = inner.unwrap_or(&text).split_whitespace().collect();
    words.join(" ")
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn edges_belong_to_the_innermost_node() {
        let index = index(
            r#"
            #link-node("000a")
            #show: node.with("0001", [Outer])
            #link-node("000b")
            #subnode("0002", [Middle])[
              #link-node("000c")
              #subnode("0003", [Inner])[#link-node("000d")]
              #link-node("000e")
            ]
            #link-node("000f")
            "#,
        );
        assert_eq!(
            sources_and_targets(&index.links),
            [
                (None, "000a"),
                (Some("0001"), "000b"),
                (Some("0002"), "000c"),
                (Some("0003"), "000d"),
                (Some("0002"), "000e"),
                (Some("0001"), "000f"),
            ]
        );
        assert_eq!(
            sources_and_targets(&index.transclusions),
            [(Some("0001"), "0002"), (Some("0002"), "0003")]
        );
    }

    #[test]
    fn link_nodes_is_one_link_per_argument() {
        let index = index(
            r#"
            #show: node.with("0001", [Note])
            #link-nodes("000a", "000b")
            "#,
        );
        assert_eq!(
            sources_and_targets(&index.links),
            [(Some("0001"), "000a"), (Some("0001"), "000b")]
        );
    }

    #[test]
    fn subnode_without_transclusion_is_still_a_node() {
        let index = index(
            r#"
            #show: node.with("0001", [Note])
            #subnode("0002", [Hidden], should-transclude: false)[#link-node("000a")]
            #subnode("0003", [Shown], should-transclude: true)[]
            "#,
        );
        let ids: Vec<&str> = index.nodes.iter().map(|node| node.id.as_str()).collect();
        assert_eq!(ids, ["0001", "0002", "0003"]);
        assert_eq!(sources_and_targets(&index.links), [(Some("0002"), "000a")]);
        assert_eq!(
            sources_and_targets(&index.transclusions),
            [(Some("0001"), "0003")]
        );
    }

    #[test]
    fn next_ids_follow_the_highest_id() {
        assert_eq!(next_ids(&[], 1).unwrap(), ["0001"]);
        assert_eq!(
            next_ids(&["000y", "0003"], 3).unwrap(),
            ["000z", "0010", "0011"]
        );
    }

    #[test]
    fn next_ids_ignore_ids_of_another_form() {
        let ids = ["0001", "zzz", "zzzzz", "ZZZZ", "+zzz", "a-name"];
        assert_eq!(next_ids(&ids, 1).unwrap(), ["0002"]);
    }

    #[test]
    fn next_ids_stop_at_the_last_id() {
        assert_eq!(next_ids(&["zzzx"], 2).unwrap(), ["zzzy", "zzzz"]);
        assert!(next_ids(&["zzzx"], 3).is_err());
        assert!(next_ids(&["zzzz"], 1).is_err());
        assert!(index("#subnode(\"zzzz\", [Title])[]").next_id().is_err());
        assert!(next_ids(&["0001"], u32::MAX).is_err());
    }

    #[test]
    fn next_ids_refuse_broken_sources() {
        let mut index = Index::default();
        index.add_source("good.typ", "#subnode(\"0001\", [Title])[]");
        index.add_source("bad.typ", "#subnode(\"0002\", [Title])[");
        let error = index.next_ids(1).unwrap_err().to_string();
        assert_eq!(error, "syntax errors in bad.typ");
    }

    fn index(text: &str) -> Index {
        let mut index = Index::default();
        index.add_source("test.typ", text);
        assert!(index.broken.is_empty());
        index
    }

    fn sources_and_targets(edges: &[Edge]) -> Vec<(Option<&str>, &str)> {
        edges
            .iter()
            .map(|edge| (edge.source.as_deref(), edge.target.as_str()))
            .collect()
    }

    fn next_ids(ids: &[&str], count: u32) -> Result<Vec<String>, String> {
        let nodes: String = ids
            .iter()
            .map(|id| format!("#subnode(\"{id}\", [Title])[]\n"))
            .collect();
        index(&nodes)
            .next_ids(count)
            .map_err(|error| error.to_string())
    }
}

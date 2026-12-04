use std::env;
use std::error::Error;
use std::fs;

use serde::Serialize;
use typst::syntax::ast::{Arg, ArrayItem, AstNode, Expr, FuncCall};
use typst::syntax::{Lines, LinkedNode, parse};

use crate::manifest::{Manifest, find_project_root};

// We leave out link and transclusion metadata, and we leave out citations
// entirely, even though arb-core represents them as links.

#[derive(Default, Serialize)]
pub struct Index {
    nodes: Vec<Node>,
    links: Vec<Edge>,
    transclusions: Vec<Edge>,
    /// The paths of sources with syntax errors
    broken: Vec<String>,
}

#[derive(Serialize)]
struct Node {
    id: String,
    /// The Typst source of the title.
    title: String,
    taxon: String,
    tags: Vec<String>,
    supersedes: Option<String>,
    path: String,
    line: usize,
}

#[derive(Serialize)]
struct Edge {
    /// The innermost node containing the edge. The arb-core module rejects
    /// links or transclusions that lie outside the scope of a node, so if we
    /// discover one of those this is `None`.
    source: Option<String>,
    target: String,
    path: String,
    line: usize,
    column: usize,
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
    fn add_source(&mut self, path: &str, text: &str) {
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

fn positional_arguments(call: FuncCall) -> impl Iterator<Item = Expr> {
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

fn string_literal(value: Expr) -> Option<String> {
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
}

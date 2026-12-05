use std::collections::BTreeMap;

use serde::Serialize;

use crate::agda::is_agda_source;
use crate::nodes::{Edge, Index};

/// The problems in the sources that we can detect without compiling.
#[derive(Serialize)]
pub struct CheckReport {
    /// The paths of sources with syntax errors.
    pub broken: Vec<String>,
    pub duplicate_ids: Vec<DuplicateId>,
    pub dangling_links: Vec<Edge>,
    pub dangling_transclusions: Vec<Edge>,
    pub dangling_supersedes: Vec<DanglingSupersedes>,
    /// Links and transclusions outside any node, which arb-core rejects.
    pub links_outside_nodes: Vec<Edge>,
    pub transclusions_outside_nodes: Vec<Edge>,
    /// The paths of Agda sources with no node of taxon `module`.
    pub modules_without_node: Vec<String>,
    /// Agda sources with more than one node of taxon `module`.
    pub modules_with_several_nodes: Vec<ModuleNodes>,
}

#[derive(Serialize)]
pub struct DanglingSupersedes {
    pub id: String,
    pub supersedes: String,
    pub path: String,
    pub line: usize,
}

#[derive(Serialize)]
pub struct ModuleNodes {
    pub path: String,
    pub ids: Vec<String>,
}

#[derive(Serialize)]
pub struct DuplicateId {
    pub id: String,
    pub definitions: Vec<Definition>,
}

#[derive(Serialize)]
pub struct Definition {
    pub path: String,
    pub line: usize,
}

impl CheckReport {
    pub fn succeeded(&self) -> bool {
        self.broken.is_empty()
            && self.duplicate_ids.is_empty()
            && self.dangling_links.is_empty()
            && self.dangling_transclusions.is_empty()
            && self.dangling_supersedes.is_empty()
            && self.links_outside_nodes.is_empty()
            && self.transclusions_outside_nodes.is_empty()
            && self.modules_without_node.is_empty()
            && self.modules_with_several_nodes.is_empty()
    }
}

pub fn check(index: &Index) -> CheckReport {
    let mut definitions: BTreeMap<&str, Vec<Definition>> = BTreeMap::new();
    for node in &index.nodes {
        definitions.entry(&node.id).or_default().push(Definition {
            path: node.path.clone(),
            line: node.line,
        });
    }
    let dangling = |edges: &[Edge]| {
        let is_dangling = |edge: &&Edge| !definitions.contains_key(edge.target.as_str());
        edges.iter().filter(is_dangling).cloned().collect()
    };
    let dangling_links = dangling(&index.links);
    let dangling_transclusions = dangling(&index.transclusions);
    let mut dangling_supersedes = Vec::new();
    for node in &index.nodes {
        if let Some(supersedes) = &node.supersedes
            && !definitions.contains_key(supersedes.as_str())
        {
            dangling_supersedes.push(DanglingSupersedes {
                id: node.id.clone(),
                supersedes: supersedes.clone(),
                path: node.path.clone(),
                line: node.line,
            });
        }
    }
    let outside_nodes = |edges: &[Edge]| {
        let is_outside = |edge: &&Edge| edge.source.is_none();
        edges.iter().filter(is_outside).cloned().collect()
    };

    let mut module_nodes: BTreeMap<&str, Vec<String>> = BTreeMap::new();
    for node in index.nodes.iter().filter(|node| node.taxon == "module") {
        let ids = module_nodes.entry(&node.path).or_default();
        ids.push(node.id.clone());
    }
    let agda_sources = index.sources.iter().filter(|path| is_agda_source(path));
    let modules_without_node = agda_sources
        .filter(|path| !module_nodes.contains_key(path.as_str()))
        .cloned()
        .collect();
    let modules_with_several_nodes = module_nodes
        .into_iter()
        .filter(|(path, ids)| is_agda_source(path) && ids.len() > 1)
        .map(|(path, ids)| ModuleNodes {
            path: path.to_string(),
            ids,
        })
        .collect();

    let duplicate_ids = definitions
        .into_iter()
        .filter(|(_, definitions)| definitions.len() > 1)
        .map(|(id, definitions)| DuplicateId {
            id: id.to_string(),
            definitions,
        })
        .collect();
    CheckReport {
        broken: index.broken.clone(),
        duplicate_ids,
        dangling_links,
        dangling_transclusions,
        dangling_supersedes,
        links_outside_nodes: outside_nodes(&index.links),
        transclusions_outside_nodes: outside_nodes(&index.transclusions),
        modules_without_node,
        modules_with_several_nodes,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn sources_without_problems_succeed() {
        let report = check(&index(&[
            (
                "a.typ",
                r#"#show: node.with("0001", [A]); #link-node("0002")"#,
            ),
            (
                "B.lagda.typ",
                r#"#show: node.with("0002", [B], taxon: "module"); #subnode("0003", [C])[]"#,
            ),
        ]));
        assert!(report.succeeded());
        assert_eq!(render(&report), "");
    }

    #[test]
    fn problems_are_listed_by_position() {
        let report = check(&index(&[
            (
                "a.typ",
                "#show: node.with(\"0001\", [A])\n#link-nodes(\"0001\", \"000x\")\n  #transclude(\"000y\")",
            ),
            ("B.lagda.typ", "#show: node.with(\"0001\", [B])"),
            (
                "c.typ",
                "#show: node.with(\"0001\", [C])\n#link-node(\"0001\"",
            ),
        ]));
        assert!(!report.succeeded());
        assert_eq!(
            render(&report),
            "B.lagda.typ: no node of taxon module\n\
             B.lagda.typ:1: duplicate ID 0001, also at a.typ:1, c.typ:1\n\
             a.typ:1: duplicate ID 0001, also at B.lagda.typ:1, c.typ:1\n\
             a.typ:2:2: link to 000x, which is no node\n\
             a.typ:3:4: transclusion of 000y, which is no node\n\
             c.typ: syntax error\n\
             c.typ:1: duplicate ID 0001, also at a.typ:1, B.lagda.typ:1\n"
        );
    }

    #[test]
    fn nodes_and_edges_out_of_place_are_problems() {
        let report = check(&index(&[
            (
                "a.typ",
                "#link-node(\"0001\")\n#transclude(\"0001\")\n\
                 #show: node.with(\"0001\", [A], supersedes: \"000x\")",
            ),
            (
                "B.lagda.typ",
                "#show: node.with(\"0002\", [B], taxon: \"module\", supersedes: \"0001\")\n\
                 #subnode(\"0003\", [C], taxon: \"module\")[]",
            ),
        ]));
        assert!(!report.succeeded());
        assert_eq!(
            render(&report),
            "B.lagda.typ: several module nodes: 0002, 0003\n\
             a.typ:1:2: link outside any node\n\
             a.typ:2:2: transclusion outside any node\n\
             a.typ:3: node 0001 supersedes 000x, which is no node\n"
        );
    }

    fn index(sources: &[(&str, &str)]) -> Index {
        let mut index = Index::default();
        for (path, text) in sources {
            index.add_source(path, text);
        }
        index
    }

    fn render(report: &CheckReport) -> String {
        let mut output = Vec::new();
        report.render(&mut output).unwrap();
        String::from_utf8(output).unwrap()
    }
}

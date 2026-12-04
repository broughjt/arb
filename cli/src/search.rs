use std::error::Error;
use std::time::{Duration, Instant};

use pagefind::api::{PagefindIndex, SyntheticFile};
use pagefind::options::PagefindServiceConfig;
use typst_bundle::VirtualFs;

const ROOT_SELECTOR: &str = ".node";
const EXCLUDE_SELECTORS: [&str; 6] = [
    ".node-meta",
    ".node-rail",
    ".backmatter",
    "pre",
    ".transclusion",
    "math[display='block']",
];

pub struct SearchReport {
    pub duration: Duration,
    pub pages: usize,
}

pub fn index(files: &VirtualFs) -> Result<(SearchReport, Vec<SyntheticFile>), Box<dyn Error>> {
    let start = Instant::now();
    let mut pages = Vec::new();
    for (path, contents) in files {
        if path.extension() == Some("html") {
            let html = String::from_utf8(contents.to_vec())?;
            pages.push((path.get_without_slash().to_string(), html));
        }
    }
    pages.sort();
    let count = pages.len();

    // Ugh, pagefind's library interface uses async. Use the current thread as a
    // tokio runtime and block on the result.
    let runtime = tokio::runtime::Builder::new_current_thread().build()?;
    let index = runtime.block_on(index_pages(pages))?;
    let report = SearchReport {
        duration: start.elapsed(),
        pages: count,
    };
    Ok((report, index))
}

async fn index_pages(pages: Vec<(String, String)>) -> Result<Vec<SyntheticFile>, Box<dyn Error>> {
    let config = PagefindServiceConfig::builder()
        .root_selector(ROOT_SELECTOR.into())
        .exclude_selectors(EXCLUDE_SELECTORS.map(String::from).to_vec())
        .build();
    let mut index = PagefindIndex::new(Some(config))?;
    // Each call parses one page. If this needs to be faster, try
    // `add_directory` on the written site instead, which parses the pages in
    // parallel.
    for (path, html) in pages {
        index.add_html_file(Some(path), None, html).await?;
    }
    Ok(index.get_files().await?)
}

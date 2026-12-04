use std::error::Error;
use std::fs;
use std::path::Path;

use pagefind::api::SyntheticFile;
use typst_bundle::VirtualFs;

pub fn publish(
    workspace: &Path,
    site: &Path,
    files: &VirtualFs,
    search: &[SyntheticFile],
) -> Result<(), Box<dyn Error>> {
    let publish = workspace.join("publish");
    for (virtual_path, contents) in files {
        let path = publish.join(virtual_path.get_without_slash());
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent)?;
        }
        fs::write(path, contents)?;
    }
    for file in search {
        let path = publish.join("pagefind").join(&file.filename);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent)?;
        }
        fs::write(path, &file.contents)?;
    }

    fs::create_dir_all(publish.join("types"))?;
    for entry in fs::read_dir(workspace.join("types"))? {
        let entry = entry?;
        fs::copy(entry.path(), publish.join("types").join(entry.file_name()))?;
    }

    // A rename cannot replace a directory that has files in it, so the old
    // site is moved away first. Deleting it first instead would leave no site
    // for as long as the deletion takes.
    let old_site = workspace.join("old-site");
    if site.exists() {
        fs::rename(site, &old_site)?;
    }
    fs::rename(&publish, site)?;
    if old_site.exists() {
        fs::remove_dir_all(&old_site)?;
    }
    Ok(())
}

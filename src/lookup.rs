//! Command-line lookups of definitions and references by assumption name.
//!
//! The whole Git repository around the looked-up path is indexed, so that references outside the
//! current directory are found too; the path only selects which definitions are meant.
use std::collections::HashMap;
use std::path::{Path, PathBuf};

use anyhow::{Context, Result, bail};
use tower_lsp::lsp_types::Range;

use crate::index::{IndexState, build_index};
use crate::model::AssumptionDoc;

/// Describe each definition of `name` that applies at or below `path`, with its explanation.
pub async fn definition_report(name: &str, path: &Path, root: Option<PathBuf>) -> Result<String> {
    let (state, path, _) = index_around(path, root).await?;
    let mut out = String::new();
    for doc in definitions(&state, name, &path)? {
        out += &heading(doc);
        if !doc.body.trim().is_empty() {
            out += doc.body.trim();
            out.push('\n');
        }
    }
    Ok(out)
}

/// List, under each definition that [`definition_report`] finds, the source lines referencing it.
pub async fn references_report(name: &str, path: &Path, root: Option<PathBuf>) -> Result<String> {
    let (state, path, root) = index_around(path, root).await?;
    let mut out = String::new();
    for doc in definitions(&state, name, &path)? {
        out += &heading(doc);
        if !doc.path.starts_with(&root) {
            eprintln!(
                "warning: only searched {}; to find all references, pass `--root {}`",
                root.display(),
                doc.path.parent().unwrap_or(&root).display()
            );
        }
        let mut hits = state.references_to(doc);
        hits.sort_by_key(|(path, hit)| (*path, hit.range.start));
        if hits.is_empty() {
            out += "no references\n";
        }
        for (path, hit) in hits {
            let bytes =
                std::fs::read(path).with_context(|| format!("reading {}", path.display()))?;
            let content = String::from_utf8_lossy(&bytes);
            let line = content.lines().nth(hit.range.start.line as usize);
            out += &format!(
                "{}: {}\n",
                location(path, hit.range),
                line.unwrap_or_default().trim()
            );
        }
    }
    Ok(out)
}

fn heading(doc: &AssumptionDoc) -> String {
    format!("{}: # {}\n", location(&doc.path, doc.range), doc.heading)
}

/// Index `root`, by default the Git repository containing `path`; also return `path` and the root, resolved.
async fn index_around(
    path: &Path,
    root: Option<PathBuf>,
) -> Result<(IndexState, PathBuf, PathBuf)> {
    let resolve = |path: &Path| {
        path.canonicalize()
            .with_context(|| format!("resolving {}", path.display()))
    };
    let path = resolve(path)?;
    let root = match root {
        Some(root) => resolve(&root)?,
        None => {
            let dir = if path.is_dir() {
                Some(path.as_path())
            } else {
                path.parent()
            };
            path.ancestors()
                .find(|dir| dir.join(".git").exists())
                .or(dir)
                .unwrap_or(&path)
                .to_path_buf()
        }
    };
    if !path.starts_with(&root) {
        bail!("{} is outside root {}", path.display(), root.display());
    }
    let state = build_index(root.clone(), HashMap::new()).await?;
    Ok((state, path, root))
}

fn definitions<'a>(
    state: &'a IndexState,
    name: &str,
    path: &Path,
) -> Result<Vec<&'a AssumptionDoc>> {
    let docs = state.definitions_at_or_below(path, name);
    if docs.is_empty() {
        bail!(
            "no definition of assumption `{name}` applies at or below {}",
            path.display()
        );
    }
    Ok(docs)
}

/// Format as `path:line:column`, relative to the current directory when inside it.
fn location(path: &Path, range: Range) -> String {
    let cwd = std::env::current_dir().and_then(|dir| dir.canonicalize());
    let shown = cwd
        .as_ref()
        .ok()
        .and_then(|cwd| path.strip_prefix(cwd).ok())
        .unwrap_or(path);
    format!(
        "{}:{}:{}",
        shown.display(),
        range.start.line + 1,
        range.start.character + 1
    )
}

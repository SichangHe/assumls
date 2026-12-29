use std::path::Path;
use std::process::Command;

/// Every relative link in the Markdown files that Git tracks leads to a file.
#[test]
fn docs_links_resolve() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let listed = Command::new("rg")
        .args([
            "--files",
            "-g",
            "*.md",
            "-g",
            "!test_data",
            "-g",
            "!node_modules",
        ])
        .current_dir(root)
        .output()
        .unwrap();
    let mut n_links = 0;
    let mut broken = Vec::new();
    for file in String::from_utf8(listed.stdout).unwrap().lines() {
        let text = std::fs::read_to_string(root.join(file)).unwrap();
        for link in text.split("](").skip(1) {
            let link = link.split([')', '#']).next().unwrap();
            if link.is_empty() || link.contains(':') {
                continue;
            }
            n_links += 1;
            if !root.join(file).parent().unwrap().join(link).exists() {
                broken.push(format!("{file}: {link}"));
            }
        }
    }
    assert!(n_links > 0, "found no links");
    assert!(broken.is_empty(), "broken links: {broken:#?}");
}

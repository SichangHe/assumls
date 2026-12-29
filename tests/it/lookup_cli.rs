use assert_cmd::Command;

/// Run a lookup inside `test_data/inheritance_test`, whose `subdir` shadows `shadowed_assumption`.
fn lookup(args: &[&str]) -> (bool, String) {
    let dir = concat!(env!("CARGO_MANIFEST_DIR"), "/test_data/inheritance_test");
    let output = Command::new(assert_cmd::cargo::cargo_bin!("assumls"))
        .current_dir(dir)
        .args(args)
        .output()
        .expect("assumls runs");
    let stdout = String::from_utf8(output.stdout).expect("output is UTF-8");
    (output.status.success(), stdout)
}

#[test]
fn definition_applying_to_a_file_is_the_nearest() {
    let (ok, stdout) = lookup(&["definition", "shadowed_assumption", "subdir/file.rs"]);
    assert!(ok);
    assert_eq!(
        stdout,
        "subdir/ASSUM.md:4:3: # shadowed_assumption\nSubdir definition - shadows root version.\n"
    );
}

#[test]
fn directory_lookup_includes_definitions_below() {
    let (ok, stdout) = lookup(&["definition", "shadowed_assumption"]);
    assert!(ok);
    assert!(stdout.contains("Root definition") && stdout.contains("Subdir definition"));
}

#[test]
fn references_exclude_shadowed_uses() {
    let (ok, stdout) = lookup(&["references", "shadowed_assumption", "root.rs"]);
    assert!(ok);
    assert_eq!(
        stdout,
        "ASSUM.md:7:3: # shadowed_assumption\nroot.rs:2:4: // @ASSUME:shadowed_assumption\n"
    );
}

#[test]
fn references_from_a_subdirectory_cover_the_repository() {
    let (ok, stdout) = lookup(&["references", "root_assumption", "subdir"]);
    assert!(ok);
    assert!(stdout.contains("root.rs:1:4:") && stdout.contains("subdir/file.rs:1:4:"));
}

#[test]
fn unknown_name_fails() {
    let (ok, stdout) = lookup(&["references", "no_such_assumption"]);
    assert!(!ok);
    assert!(stdout.is_empty());
}

use anyhow::Result;
use assert_cmd::Command;
use insta::assert_snapshot;
use std::path::PathBuf;

fn ws(path: &str) -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join(path)
}

#[test]
fn check_succeeds_on_valid_workspace() -> Result<()> {
    let assert = Command::new(assert_cmd::cargo::cargo_bin!("assumls"))
        .env("RUST_LOG", "off")
        .arg("check")
        .arg(ws("test_data/cli_valid"))
        .assert()
        .success();
    let out = assert.get_output();
    let body = format!(
        "stdout:\n{}stderr:\n{}",
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr)
    );
    assert_snapshot!("check_ok", body);
    Ok(())
}

#[test]
fn check_walks_parent_scopes() -> Result<()> {
    Command::new(assert_cmd::cargo::cargo_bin!("assumls"))
        .env("RUST_LOG", "off")
        .arg("check")
        .arg(ws("src"))
        .assert()
        .success();
    Ok(())
}

#[test]
fn check_fails_on_missing_definition() -> Result<()> {
    let assert = Command::new(assert_cmd::cargo::cargo_bin!("assumls"))
        .env("RUST_LOG", "off")
        .arg("check")
        .arg(ws("test_data/cli_invalid"))
        .assert()
        .failure();
    let out = assert.get_output();
    let body = format!(
        "status: {:?}\nstdout:\n{}stderr:\n{}",
        out.status.code(),
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr)
    );
    assert_snapshot!("check_missing_def", body);
    Ok(())
}

#[test]
fn check_errors_when_tools_missing() -> Result<()> {
    let assert = Command::new(assert_cmd::cargo::cargo_bin!("assumls"))
        .env("PATH", "")
        .env("RUST_LOG", "off")
        .arg("check")
        .arg(ws("test_data/cli_valid"))
        .assert()
        .failure();
    let out = assert.get_output();
    let body = format!(
        "status: {:?}\nstdout:\n{}stderr:\n{}",
        out.status.code(),
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr)
    );
    assert_snapshot!("check_missing_tools", body);
    Ok(())
}

#[test]
fn check_fails_on_duplicate_definition() -> Result<()> {
    let assert = Command::new(assert_cmd::cargo::cargo_bin!("assumls"))
        .env("RUST_LOG", "off")
        .arg("check")
        .arg(ws("test_data/cli_duplicate"))
        .assert()
        .failure();
    let out = assert.get_output();
    let body = format!(
        "status: {:?}\nstdout:\n{}stderr:\n{}",
        out.status.code(),
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr)
    );
    assert_snapshot!("check_duplicate_def", body);
    Ok(())
}

#[test]
fn check_warns_on_cross_scope_duplicate_body() -> Result<()> {
    let assert = Command::new(assert_cmd::cargo::cargo_bin!("assumls"))
        .env("RUST_LOG", "off")
        .arg("check")
        .arg(ws("test_data/cli_duplicate_scope"))
        .assert()
        .success();
    let out = assert.get_output();
    let body = format!(
        "status: {:?}\nstdout:\n{}stderr:\n{}",
        out.status.code(),
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr)
    );
    assert_snapshot!("check_duplicate_scope", body);
    Ok(())
}

#[test]
fn check_hints_to_move_definition_to_common_parent() -> Result<()> {
    let assert = Command::new(assert_cmd::cargo::cargo_bin!("assumls"))
        .env("RUST_LOG", "off")
        .arg("check")
        .arg(ws("test_data/cli_move_to_parent"))
        .assert()
        .failure();
    let out = assert.get_output();
    let body = format!(
        "status: {:?}\nstdout:\n{}stderr:\n{}",
        out.status.code(),
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr)
    );
    assert_snapshot!("check_move_to_parent_hint", body);
    Ok(())
}

#[test]
fn check_fails_on_tag_without_any_assum_file() -> Result<()> {
    let dir = std::env::temp_dir().join(format!("assumls_no_assum_file_{}", std::process::id()));
    std::fs::create_dir_all(&dir)?;
    std::fs::copy(ws("test_data/no_assum_file/main.rs"), dir.join("main.rs"))?;
    let output = Command::new(assert_cmd::cargo::cargo_bin!("assumls"))
        .arg("check")
        .arg(&dir)
        .output()?;
    std::fs::remove_dir_all(&dir)?;
    assert_eq!(output.status.code(), Some(1));
    assert!(
        String::from_utf8_lossy(&output.stdout)
            .contains("add `# undocumented_assumption` to `ASSUM.md`")
    );
    Ok(())
}

#[test]
fn check_warns_on_mistyped_tags() -> Result<()> {
    let output = Command::new(assert_cmd::cargo::cargo_bin!("assumls"))
        .arg("check")
        .arg(ws("test_data/cli_mistyped"))
        .output()?;
    let advice = "write the name right after the colon, only in lowercase letters, digits and `_`, starting with a letter";
    let warning =
        |at: &str, tag: &str| format!("main.rs:{at}: warning: mistyped tag `{tag}`: {advice}\n");
    assert_eq!(
        String::from_utf8(output.stdout)?,
        [
            warning("2:4", "@ASSUME: net"),
            warning("3:4", "@ASSUME:Net"),
            warning("4:6", "@ASSUME:netWork"),
            warning("5:4", "@ASSUME:net-work"),
        ]
        .concat()
    );
    assert_eq!(output.status.code(), Some(0));
    Ok(())
}

#[test]
fn check_explains_wrong_paths() -> Result<()> {
    for (path, problem) in [
        ("test_data/cli_valid/main.rs", "is not a directory"),
        ("test_data/nonexistent", "does not exist"),
    ] {
        let output = Command::new(assert_cmd::cargo::cargo_bin!("assumls"))
            .arg("check")
            .arg(ws(path))
            .output()?;
        assert_eq!(output.status.code(), Some(1));
        assert!(String::from_utf8(output.stderr)?.contains(problem));
    }
    Ok(())
}

#[test]
fn check_survives_closed_output() -> Result<()> {
    let (reader, writer) = std::io::pipe()?;
    drop(reader);
    let output = std::process::Command::new(assert_cmd::cargo::cargo_bin!("assumls"))
        .arg("check")
        .arg(ws("test_data/cli_invalid"))
        .stdout(writer)
        .stderr(std::process::Stdio::piped())
        .output()?;
    assert_eq!(output.status.code(), Some(1));
    assert_eq!(String::from_utf8(output.stderr)?, "");
    Ok(())
}

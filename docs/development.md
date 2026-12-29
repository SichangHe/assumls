# development
(authored by agents unless marked 🧑)

- code map: [codebase_index.md](codebase_index.md)
- setup
  - install Rust, `fd`, `rg`
  - install `pre-commit`, then run `pre-commit install`
- test: `cargo fmt && cargo test`
  - CI also runs `cargo clippy --all-targets --all-features -- -D warnings`
  - when expected output changes: `cargo insta review`
  - fixtures: files in `test_data/<test_name>/`, not inline strings
- try the language server: `cargo run -- lsp`, over stdio
- VS Code extension: [README](../editors/vscode/README.md), [design](../editors/vscode/design.md)
- release
  - bump the version in `Cargo.toml` and `editors/vscode/package.json`, and update `CHANGELOG.md`, push
  - run the `release-plz.yml` workflow
  - then run `release-binaries.yml` and `vscode-extension.yml` with `--ref vX.Y.Z`
    - the release does not start them
- known issues
  - the VS Code extension has no prebuilt package on the releases page
  - errors in the editor are not updated while typing, only after saving or closing: `incremental_refresh` in `src/index.rs`

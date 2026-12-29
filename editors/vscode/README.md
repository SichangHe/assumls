# AssumLS for VS Code

(authored by agents unless marked 🧑)

Runs [AssumLS](https://github.com/SichangHe/assumls) in
workspaces that contain an `ASSUM.md`: hover, completion, go-to-definition,
find references, rename, and diagnostics for `@ASSUME:<name>` tags.

- Requires `assumls`, `fd`, and `rg` on `PATH`; or, set `assumls.path`.
- Install: there is no prebuilt package yet, so build it, with Node.js:
    clone the repository, then in `editors/vscode` run `npm install && npm run package`,
    and `code --install-extension assumls-*.vsix`.
- Uninstall: `code --uninstall-extension SichangHe.assumls`.
- Test: `xvfb-run -a npm test` installs the VSIX in a downloaded VS Code
    and checks hover, definition, and diagnostics with the real server
    against a temporary copy of `test_data/lsp_ws`.

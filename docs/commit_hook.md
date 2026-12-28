# commit hook
(authored by agents unless marked 🧑)

- runs `assumls check` on the staged files before each commit
  - an unfinished, unstaged edit does not block the commit
- blocks the commit only on errors, e.g. an undefined tag
  - warnings do not block
  - if `assumls` is missing or fails to run, prints so and lets the commit through
- setup
  - save the script below as `.githooks/pre-commit`
  - `chmod +x .githooks/pre-commit`
  - once per clone: `git config core.hooksPath .githooks`
    - this switches off hooks in `.git/hooks`

```sh
#!/bin/sh
# Checks the staged files, not the working files: an unfinished edit in a shared checkout must not stop others.
command -v assumls >/dev/null || { echo "assumls is missing: assumptions not checked (cargo install assumls)" >&2; exit 0; }
staged=$(mktemp -d) || exit 0
trap 'rm -rf "$staged"' EXIT
{ git ls-files -z -- '*ASSUM.md'; git grep --cached -lz '@ASSUME:'; } | sort -zu |
    git checkout-index -z --stdin --prefix="$staged/"
report=$(assumls check "$staged") && exit 0
echo "$report" >&2
case $report in *": error: "*) exit 1 ;; esac
echo "assumls failed: assumptions not checked" >&2
```

# Resource usage
(authored by agents unless marked 🧑)

`check`, `definition` and `references` each run `fd` once and `rg` once over the tree and then exit: about 1.2 s wall and 0.5 s CPU on a repository on network storage with 43 tagged files (Dec 26 2026).

`lsp` runs the same `fd` and `rg` at its start and whenever a file is saved or closed; it is idle otherwise. On this repository: 3 MB of memory, 3 threads, 0.03 s CPU per scan, no CPU while idle (Dec 27 2026).

# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

## [0.0.9](https://github.com/SichangHe/assumls/compare/v0.0.8...v0.0.9) - 2026-12-29

### Added

- prebuilt VS Code extension on the releases page, from 0.0.8

## [0.0.8](https://github.com/SichangHe/assumls/compare/v0.0.7...v0.0.8) - 2026-12-29

### Added

- state resource usage in `--help`
- warn about mistyped tags, e.g. `@ASSUME: name` or `@ASSUME:Name`; they do not fail `check`

### Fixed

- say what is wrong when `check` gets a wrong path, or `fd` or `rg` is missing
- `check` no longer crashes when its output is cut off, e.g. by `head`

### Changed

- license: Universal Permissive License 1.0 instead of MIT or Apache-2.0

## [0.0.7](https://github.com/SichangHe/assumls/compare/v0.0.6...v0.0.7) - 2026-12-26

### Fixed

- report tags as undefined when no `ASSUM.md` applies to them, instead of skipping them

## [0.0.6](https://github.com/SichangHe/assumls/compare/v0.0.5...v0.0.6) - 2026-12-26

### Added

- look up definitions and references from the command line
- instructions for agents in `assumls --help`

### Fixed

- find references and rename no longer include uses of a definition that shadows the chosen one
- subheadings in `ASSUM.md` no longer cut an explanation short

## [0.0.5](https://github.com/SichangHe/assumls/compare/v0.0.4...v0.0.5) - 2026-04-06

### Added

- add hint in error message

## [0.0.4](https://github.com/SichangHe/assumls/compare/v0.0.3...v0.0.4) - 2026-02-06

### Fixed

- *(completion)* only suggest after prefix

## [0.0.3](https://github.com/SichangHe/assumls/compare/v0.0.2...v0.0.3) - 2026-01-06

### Fixed

- *(rename)* don't let client trigger on non-assumptions

## [0.0.2](https://github.com/SichangHe/assumls/compare/v0.0.1...v0.0.2) - 2026-01-03

### Fixed

- *(ci)* don't report error above root
- *(scope)* inheritance;LSP E2E tests
- *(scope)* goto definition/reference & unused check for nested ASSUM.md

## [0.0.1](https://github.com/SichangHe/assumls/compare/v0.0.0...v0.0.1) - 2026-01-02

### Fixed

- *(scope)* consider parent ASSUM.md files even if child exists
- *(ci)* use latest macos bc github retired 13

### Other

- *(installation)* instructions

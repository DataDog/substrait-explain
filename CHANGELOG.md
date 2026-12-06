# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [0.9.1](https://github.com/DataDog/substrait-explain/compare/v0.9.0...v0.9.1) - 2026-12-06

### Bug Fixes

- parse clustered sort directions ([#216](https://github.com/DataDog/substrait-explain/pull/216))

### Features

- support window function expressions ([#217](https://github.com/DataDog/substrait-explain/pull/217))

## [0.9.0](https://github.com/DataDog/substrait-explain/compare/v0.8.0...v0.9.0) - 2026-08-17

### Features

- *(extensions)* support homogeneous tuple arguments ([#208](https://github.com/DataDog/substrait-explain/pull/208))
- Support expressions inside Sort relations
- interval day to second support ([#183](https://github.com/DataDog/substrait-explain/pull/183))
- *(extensions)* [**breaking**] improve argument handling ([#203](https://github.com/DataDog/substrait-explain/pull/203))
- added support for setting common defaults explicitly ([#207](https://github.com/DataDog/substrait-explain/pull/207))

### Refactoring

- *(extensions)* [**breaking**] centralize argument extraction ([#205](https://github.com/DataDog/substrait-explain/pull/205))
- *(parser)* extract shared components ([#187](https://github.com/DataDog/substrait-explain/pull/187))

## [0.8.0](https://github.com/DataDog/substrait-explain/compare/v0.7.0...v0.8.0) - 2026-08-10

### Bug Fixes

- undo incorrect left anti/semi join tests and re-do the original join TODO comment in relations.rs ([#194](https://github.com/DataDog/substrait-explain/pull/194))
- fix aggregate expression outputs ([#181](https://github.com/DataDog/substrait-explain/pull/181))

### Features

- *(extensions)* [**breaking**] Add context to to_args in Explainable trait ([#202](https://github.com/DataDog/substrait-explain/pull/202))
- added support for post join filter ([#191](https://github.com/DataDog/substrait-explain/pull/191))
- added support for filters on virutal table read rels ([#192](https://github.com/DataDog/substrait-explain/pull/192))
- precision literal implementations ([#178](https://github.com/DataDog/substrait-explain/pull/178))
- added a unit test and roundtrip test for right anti joins ([#190](https://github.com/DataDog/substrait-explain/pull/190))
- added a unit test for right semi joins, and extended test join relation right semi types round trip with a RightSemi case ([#189](https://github.com/DataDog/substrait-explain/pull/189))
- add explicit emit output grammar and parsing support ([#173](https://github.com/DataDog/substrait-explain/pull/173))
- implemented cross relations ([#180](https://github.com/DataDog/substrait-explain/pull/180))
- added support for set relations ([#172](https://github.com/DataDog/substrait-explain/pull/172))
- added versioning to plans, and textifies versions from substrait plans ([#168](https://github.com/DataDog/substrait-explain/pull/168))

### Refactoring

- *(textify)* extract shared textify components ([#186](https://github.com/DataDog/substrait-explain/pull/186))

## [0.7.0](https://github.com/DataDog/substrait-explain/compare/v0.6.0...v0.7.0) - 2026-07-02

### Bug Fixes

- require output type on scalar and aggregate function calls ([#153](https://github.com/DataDog/substrait-explain/pull/153))
- zero arg textification and parsing fix ([#150](https://github.com/DataDog/substrait-explain/pull/150))

### Documentation

- add agent contribution guidance ([#164](https://github.com/DataDog/substrait-explain/pull/164))

### Features

- [**breaking**] Allow multi-row virtual tables to be emitted ([#167](https://github.com/DataDog/substrait-explain/pull/167))
- Added chunk logic to support multi-line virtual tables ([#166](https://github.com/DataDog/substrait-explain/pull/166))
- u!-prefix support for user-defined types and function signatures ([#154](https://github.com/DataDog/substrait-explain/pull/154))
- *(parser)* support typed null literals ([#156](https://github.com/DataDog/substrait-explain/pull/156))
- adding precision time compound types ([#149](https://github.com/DataDog/substrait-explain/pull/149))

### Refactoring

- *(api)* privatize parser and textifier internals ([#140](https://github.com/DataDog/substrait-explain/pull/140))
- refactor!(api): narrow parser internals ([#138](https://github.com/DataDog/substrait-explain/pull/138))

### Test

- *(api)* move tests and examples to public surface ([#139](https://github.com/DataDog/substrait-explain/pull/139))

## [0.6.0](https://github.com/DataDog/substrait-explain/compare/v0.5.0...v0.6.0) - 2026-06-01

### Features
- [**breaking**] upgrading to new substrait dependency required removing support for URIs, and unimplemented "support" for lambda expressions / references (https://github.com/DataDog/substrait-explain/pull/141)
 
### Bug Fixes 
- adding support for root reference root type on fieldReferences

## [0.5.0](https://github.com/DataDog/substrait-explain/compare/v0.4.0...v0.5.0) - 2026-05-28

### Features

- *(extensions)* [**breaking**] support extension table reads ([#129](https://github.com/DataDog/substrait-explain/pull/129))

### Refactoring

- *(parser)* generalize relation addendum handling ([#132](https://github.com/DataDog/substrait-explain/pull/132))

### Test

- add extension table read examples ([#130](https://github.com/DataDog/substrait-explain/pull/130))

## [0.4.0](https://github.com/DataDog/substrait-explain/compare/v0.3.2...v0.4.0) - 2026-05-27

### Bug Fixes

- adding support for root reference root type on fieldReferences ([#134](https://github.com/DataDog/substrait-explain/pull/134))

### Documentation

- clarify squash-merge and admin-only tagging in RELEASING.md ([#120](https://github.com/DataDog/substrait-explain/pull/120))

### Features

- [**breaking**] rich proto types in ExtensionArgs for Explainable trait ([#102](https://github.com/DataDog/substrait-explain/pull/102))

## [0.3.2](https://github.com/DataDog/substrait-explain/compare/v0.3.1...v0.3.2) - 2026-04-29

### Bug Fixes
- CLI text parsing now passes extension registry so text with custom extensions (registered via run_with_extensions) now work
- refactored emit handling and advanced extension handling by bringing them into the RelationParsePair trait 

### Features
- added support for VirtualTable Read with inline formatting
- added support for tuples as extension arguments


## [0.3.1](https://github.com/DataDog/substrait-explain/compare/v0.3.0...v0.3.1) - 2026-04-08

### Bug Fixes

- fix to output columns
- fixing bug and refactoring rel and relation types for advanced extensions
- fixes based on ai review
- fixing conflict after merge
- fixed code after review
- fixes based on PR comments
- fixed bug

### Documentation

- fix 9 rustdoc warnings (broken links, redundant targets)

### Features

- include nullability on literals ([#88](https://github.com/DataDog/substrait-explain/pull/88))
- implementation for function signature in function Anchors ([#82](https://github.com/DataDog/substrait-explain/pull/82))

### Refactoring

- refactoring line node based on PR comments

## [0.3.0](https://github.com/DataDog/substrait-explain/compare/v0.2.0...v0.3.0) - 2026-03-12

### Bug Fixes

- resolve merge conflicts between cli-fail-on-failure and main
- *(extensions)* check type URL conflicts before mutating registry state
- add empty args support and use proper string unescaping
- remove dead code and fix documentation issues
- replace expression panics with typed variants and escape string literals
- fixing bug in parsing of if_clause
- fixing missed labelling

### Documentation

- note TODO for conventional commit CI enforcement
- document namespace registry for extension types
- document extension system and registry

### Features

- *(extensions)* namespace registry for relation/enh/opt
- simplify extension arg parsing with ArgsExtractor
- implement extension system with registry and Any encoding

### Refactoring

- *(extensions)* redesign ExtensionArgs with IndexMap and public fields
- *(extensions)* separate error types and make register() fallible
- simplify extension traits and improve examples
- centralize parser context and enforce hard errors
- improve extension parsing and textify
- move fixture methods to dedicated module

## [0.2.0] - 2025-12-01

### Features

- Extension system with registry, namespace support, and `Any` protobuf encoding
- `ExtensionLeaf`, `ExtensionSingle`, and `ExtensionMulti` relation types
- IfThen conditional expression support
- Date/time literal textifier support
- Float and boolean literal parsing
- CLI format auto-detection from file extensions

### Refactoring

- Redesigned `ExtensionArgs` with `IndexMap` and public fields
- Separated extension error types and made `register()` fallible
- Centralized parser context with enforced hard errors

## [0.1.0] - 2025-07-07

Initial release.

- Parse Substrait protobuf plans to human-readable text format
- Format human-readable text back to Substrait protobuf
- Support for Read, Project, Filter, Aggregate, Join, Sort, Fetch, and Root relations
- Extension system for function/type URNs and anchors
- CLI tool with `convert` and `validate` commands
- Pest-based PEG parser for the text format
- Roundtrip testing infrastructure

[0.2.0]: https://github.com/DataDog/substrait-explain/compare/v0.1.0...v0.2.0
[0.1.0]: https://github.com/DataDog/substrait-explain/releases/tag/v0.1.0

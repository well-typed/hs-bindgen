# Developer Documentation

This folder contains documentation specifically for developers working
on `hs-bindgen`. The documentation here focuses on development workflows,
environment setup, and building examples rather than end-user usage. As such,
this is intended for contributors and maintainers of `hs-bindgen`.

For user-facing documentation about using `hs-bindgen` in your projects,
please refer to the [main documentation](../manual).

## Contents

- [Development Environment](dev-environment.md): Instructions for setting up your
  development environment on Linux, NixOS, macOS, and Windows, including
  platform-specific quirks and requirements.
- [Managing Dependencies](dependencies.md): Location of Hackage and git pins,
  how to bump a git-pinned dependency.
- [Manual Style Guide](manual-style-guide.md): Manual style guide.
- [Building the Manual](building-manual.md): Detailed instructions for building
  and running the manual on all supported platforms (Linux, macOS, and
  Windows).
- [Continuous Integration](ci.md): The tiered CI setup: which jobs run on pull
  requests, in the merge queue, on `main` and nightly.
- [Project-structure.md](project-structure.md): Overview of the project
  structure and codebase organization to help new developers understand
  the repository layout.
- [Generated Code](generated-code.md): Rules the generated Haskell code
  follows, such as which modules it imports and how.
- [Library Mode](library-mode.md): How `preprocess --library` gives each
  header of a C library its own modules, and why it works the way it does.
- [Binding Specifications](binding-spec.md): Versioning of binding
  specification files and the compatibility rules between versions.
- [Nomenclature](nomenclature.md): Agreed terms for the outcomes of the parse
  and select passes and for binding specification effects.
- [Tests](testing.md): Guide to running tests, test structure, and
  testing best practices for the project.
- [Macros](macros.md): How macros are handled internally, such as finding the
  source range of a declaration for reparsing.
- [Internal Commands](internal-commands.md): Documentation for the
  `hs-bindgen-cli internal` commands used during development.
- [Troubleshooting](troubleshooting.md): Collection of troubleshooting
  recipes.
- [Release Process](release-process.md): Checklist for releasing
  `hs-bindgen` and `hs-bindgen-runtime` to Hackage.

## Quick Start

1. Follow the environment setup guide for your platform in
   [dev-environment.md](dev-environment.md)
2. Build and run the manual following the instructions in
   [building-manual.md](building-manual.md)
3. If you encounter issues, check the platform-specific troubleshooting
   sections in those files

## Useful discussion threads

- [Clang vs GCC backend](https://github.com/well-typed/hs-bindgen/issues/847)
- [Binding generation examples](https://github.com/well-typed/hs-bindgen/issues/91)

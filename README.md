Network
========

[![Build with Alire](https://github.com/reznikmm/network/actions/workflows/alire.yml/badge.svg)](https://github.com/reznikmm/network/actions/workflows/alire.yml)
[![REUSE status](https://api.reuse.software/badge/github.com/reznikmm/network)](https://api.reuse.software/info/github.com/reznikmm/network)

Ada project network packaged as an Alire crate.

## What Is Included

This repository is a minimal starting point for an asynchronous network library in Ada 2022 with:

- a library crate in the repository root
- a separate testsuite crate in `testsuite/` (empty for now)
- CI workflows for build/test (`alire.yml`) and REUSE compliance (`reuse.yml`)
- SPDX and [REUSE](https://reuse.software/) metadata (`REUSE.toml`, `LICENSES/`)

Key directories and files:

- `source/` - library units (`Network` package)
- `network.gpr` - root GPR project file for the library
- `alire.toml` - root crate metadata and test action
- `testsuite/` - separate Alire crate for tests
- `AGENTS.md` - repository-specific instructions for coding agents

## Requirements

- [Alire](https://alire.ada.dev/)
- GNAT toolchain compatible with Ada 2022

## Build And Test

From repository root:

```sh
alr build
alr test
```

Run testsuite crate directly:

```sh
alr -C testsuite run
```

## Using This Network

TBD

## Maintainer

[Max Reznik](https://github.com/reznikmm)

## License

Licensed under Apache-2.0 WITH LLVM-exception. See `LICENSES/` and `REUSE.toml`.


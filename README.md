# NitTLA

A minimal Git-like version control system specified in TLA+ and implemented in OCaml.

> **Branch policy:** All changes and pull requests should target the `staging` branch.

## Layout

- `GitMVP.tla` / `NitTLA.tla` — TLA+ specifications
- `lib/` — core OCaml library (`Nit`)
- `bin/` — CLI entry point
- `test/` — unit tests, integration tests, and shared helpers

## Commands

### OCaml

```sh
dune build
dune runtest
```

### TLA+

```sh
make check   # Model-check with TLC
make parse   # Run SANY syntax/semantic checks
```

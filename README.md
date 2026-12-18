# NitTLA

Nit is a minimal version control system specified in TLA+ and implemented in OCaml.

> **Branch policy:** All changes and pull requests should target the `staging` branch.

## Build and check

From the project root, with OCaml, opam, Dune and Java installed, run

```sh
opam install . --deps-only
dune build
dune runtest
make setup           # Download the pinned TLC jar
make parse           # Parse NitMVP.tla
make check           # Check the bounded commit model
make check-witness   # Run the OCaml/TLC integration tests
```

If the pinned download is unavailable, set `TLA_JAR` to the absolute path of
a trusted `tla2tools.jar` with `-dumpTrace json` support and skip `make setup`.
The default path is `.tools/tla2tools.jar` relative to the working directory.

## Verify a local repository

From the NitTLA project root, set up the command for this shell session.

```sh
alias nit="$PWD/_build/default/bin/main.exe"
export TLA_JAR="${TLA_JAR:-$PWD/.tools/tla2tools.jar}"
```

Run `nit verify` in the directory containing `.nit`.

```sh
cd /path/to/repo
nit verify
```

`verify` reads the source repository and replays a possible history in a fresh
temporary directory. After the replay, it compares HEAD, every branch tip and
the unordered parent sets of all reachable commits. Success prints
the witness and exits 0. An exhausted search exits 2. Invalid input, tool
errors and replay failures exit 1.

Start with a few commits and two or three branches. Search cost grows
quickly with branching. Run `bash scripts/demo.sh` from the NitTLA project
root to try both a valid and an unreachable history.

## How the witness works

[Witness.tla](Witness.tla) uses the actions of [NitMVP.tla](NitMVP.tla).
Each time the model creates a commit, TLC chooses an unused target node
with the same parents under the mapping so far. This explores alternative
creation orders without guessing timestamps. Since the model never removes
commits or branches, the target supplies the search bounds.

A counterexample to `NotReached` gives a trace to the target.
[The OCaml verifier](lib/verify.ml) turns state changes into calls to
[Repo](lib/repo.ml) and checks the final mapping against the input DAG.

The witness uses synthetic messages and empty file trees. It establishes
reachability and checks one replay. It cannot recover the original command
sequence or verify file contents, merge conflicts, unreachable objects,
remote operations or all possible OCaml executions.

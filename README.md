# NitTLA

A starter TLA+ project with a bounded counter, a TLC model configuration, and
reproducible command-line checks.

## Quick start

Install Java (Java 21 recommended), `make`, and `curl`, then run:

```sh
make check
```

The first run downloads the official TLA+ tools 1.7.4 JAR to `.tools/` and
verifies its SHA-256 checksum. No JARs or generated state data are committed.
`make parse` runs the syntax and semantic checker without exploring states.
To select a particular Java installation, pass `JAVA=/path/to/java` to `make`.

## Open in TLA+ Toolbox

On macOS, install the GUI with `brew install --cask 'tla+-toolbox'`, then launch
it from Applications or run `make toolbox`. Toolbox 1.7.4 uses Rosetta on
Apple Silicon and includes its own Java runtime.

1. Choose **File > Open Spec > Add New Spec**.
2. Browse to this repository's `NitTLA.tla` and finish adding the specification.
3. Choose **TLC Model Checker > New Model** and name it `Counter`.
4. In **Model Overview**, select the temporal formula `Spec` as the behavior
   specification and assign the constant `Max` the value `3`.
5. Add `TypeOK` under invariants and `ReturnsToZero` under temporal properties.
6. Run the model. Expect 4 distinct states with no errors.

The GUI keeps its own model settings; `NitTLA.cfg` is the tracked configuration
for command-line TLC and CI. If you change GUI settings, update the `.cfg`
file too when you want the command-line check to match. Toolbox metadata is
ignored by Git.

## Starter specification

`NitTLA.tla` increments `count` from zero through `Max`, then resets it.
`TypeOK` checks that the counter stays within bounds. `ReturnsToZero` checks
that it returns to zero infinitely often; weak fairness in `Spec` requires
progress. This is a finite example meant to be replaced with your system.

`NitTLA.cfg` sets `Max = 3` and enables both checks. The GitHub Actions workflow
runs the same `make check` command on pushes and pull requests.

## Repository conventions

- Keep `.tla` specifications and `.cfg` model configurations in Git.
- Keep tool downloads, TLC state directories, and Toolbox workspaces local.
- Run `make check` before committing; use `make clean` to remove TLC states.

References: [TLA+ documentation](https://lamport.azurewebsites.net/tla/tla.html)
and [Toolbox documentation](https://tla.msr-inria.inria.fr/tlatoolbox/doc/contents.html).

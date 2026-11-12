# NitTLA

A starter TLA+ project using the maintained **TLA+ extension for VS Code** and
the command-line TLC model checker. Both use the same project-pinned tools
and the tracked `NitTLA.cfg` model configuration.

## Quick start

Prerequisites: Java (25 LTS recommended), `make`, and `curl`.

```sh
make check
```

The first run downloads the official **1.8.0 prerelease build of 2026-11-06**
to `.tools/tla2tools.jar` and verifies its SHA-256 checksum. The download is
pinned to a GitHub release asset ID, not the changing latest-build URL.
Upstream still labels 1.8.0 a prerelease; 1.7.4 is the older stable release.
The GitHub Actions workflow runs the same check with Java 25.

## VS Code

```sh
code --install-extension tlaplus.vscode-ide
make editor
```

`make editor` installs the pinned tools if needed, then opens this folder
and `NitTLA.tla` in VS Code. Open the **folder**, rather than only the file,
so the extension picks up the project settings.

- Open `NitTLA.tla` and click the play button, or run **TLA+: Check model
  with TLC** from the Command Palette (`Cmd+Shift+P` on macOS).
- The extension uses the adjacent `NitTLA.cfg`. Results and counterexample
  traces appear in its model-checking panel.
- **TLA+: Parse module** checks syntax and semantics.
- **TLA+: Check and debug model with TLC** supports interactive debugging.
- `Cmd+Shift+B` runs the default build task: the same `make check` used by CI.

`.vscode/extensions.json` recommends the official extension. Workspace settings
select the project JAR, a 2 GB editor heap, and one TLC worker. The classpath
is relative to the specification's directory; adjust it if you move specs
into subdirectories. For Cursor or another compatible editor, install the same
extension and open this folder after running `make setup`.

The extension discovers Java from your environment. To override it, set
**TLA+ > Java: Home** in your editor's user settings. For command-line checks,
pass `JAVA=/path/to/java` to `make`.

### Mathematical symbols in the editor

The recommended **Prettify Symbols Mode (Continued)** extension displays TLA+
operators as mathematical symbols, such as `/\` as `∧`, `\in` as `∈`,
`[]` as `□`, and `<>` as `◇`. This only changes the editor display; source
files and ordinary copy/paste retain the original text. Moving the cursor
onto a symbol reveals its source spelling. Run **Prettify Symbols Mode
(Continued): Toggle** from the Command Palette to switch the display on or off.

Section comments written as `\* --- Title ---` appear as clean Unicode
dividers with emphasized labels. Ordinary line comments use a subdued `│`
marker. Divider and marker colors adapt to light and dark themes; these
decorations also leave the source unchanged.

## Commands

```sh
make setup   # Download and verify the pinned tools
make check   # Check safety and liveness with TLC
make parse   # Run SANY syntax and semantic checks
make editor  # Open the configured VS Code workspace
make clean   # Remove TLC's generated state directory
```

## Starter specification

`NitTLA.tla` increments `count` from zero through `Max`, then resets it.
`TypeOK` checks that the counter stays within bounds. `ReturnsToZero` checks
that it returns to zero infinitely often; weak fairness in `Spec` requires
progress. This finite example is meant to be replaced with your system.

`NitTLA.cfg` sets `Max = 3` and enables both checks. Expect **4 distinct
states and no errors**. Keep specifications, configurations, and editor tasks
in Git; downloaded JARs, TLC output, and legacy Toolbox metadata are ignored.

## Updating the tools

The editor extension can update normally. The project's TLC version stays
pinned for consistent editor and CI results. To update it, select a new
official release asset, change `version`, `asset_id`, and `sha256` in
`scripts/setup-tools.sh`, then run `make setup` and `make check`. If upstream
deletes the pinned prerelease asset, the download fails rather than silently
substituting another build; select and verify a replacement asset.

TLA+ Toolbox is no longer maintained and is not required for this project.
See the [official migration guide](https://docs.tlapl.us/using:vscode:migrating_from_tlatoolbox),
[extension documentation](https://github.com/tlaplus/vscode-tlaplus), and
[Learn TLA+](https://learntla.com/).

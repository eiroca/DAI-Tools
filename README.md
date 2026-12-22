# DAI-Tools

Tools to inspect and convert files for the DAI computer. It provides:

- **DAITools** — graphical converter (Lazarus LCL).
- **DTcli** — command-line converter for scripts and batch jobs.

Conversions cover DAI binary formats (BIN, SBIN, DAI, dumps), DAI graphics
(frame buffers, HRFB, PNG), audio (WAV), and tokenized BASIC programs
(`BAS` / DAI BASIC).

See the [User Manual](docs/Manual.md) for GUI image-conversion workflow and
filter details.

## Building

Requires Free Pascal / Lazarus with `lazbuild` (and the LCL/LCLBase packages).

```sh
cd src/pascal/main
lazbuild DAITools.lpi   # GUI
lazbuild DTcli.lpi      # CLI
```

Build artifacts are placed in `src/pascal/main/DAI-Tools/` unless the
`BUILD_PATH` environment variable is set. Build modes are `Default`, `Debug`,
and `Release` (e.g. `lazbuild --build-mode=Release DTcli.lpi`).

## Running tests

Library unit tests use FPCUnit and live in `src/pascal/tests`:

```sh
cd src/pascal/tests
lazbuild tests.lpi
./tests/Default/tests --format=plain --all
```

Set `BUILD_PATH` to place build artifacts elsewhere, for example
`BUILD_PATH=/tmp/dai-build/ lazbuild tests.lpi` and run
`/tmp/dai-build/tests/Default/tests --format=plain --all`.

## Using DTcli

```sh
DTcli --help
DTcli --convert-file='DAI_(bin)' input.bas -o output.dai
DTcli --convert-graphic='PNG_(full)' image.png -o preview.png
DTcli --convert-frame='DAI_(bin)' frame1.bin frame2.bin
```

The conversion type argument is the output filter name shown by `--help`
(spaces in filter display names are replaced by underscores). A `metadata.json`
sidecar with segment addresses and lengths is written next to the output.

## Using the GUI

The GUI reads its working, archive, and font files relative to the executable:

```text
DAI/working/    working area
DAI/archive/    archive of DAI programs
DAI/ROMS/nch.bin    DAI font
```

Copy or link the repository's `DAI/` directory alongside the built
`DAITools` executable before running it.

## Repository layout

- `src/pascal/main/` — Lazarus projects and Pascal sources.
  - `gui/` — GUI form and format filter registry (`uFilters.pas`).
  - `lib/` — core units: segments and metadata, DAI file formats, graphics,
    audio, and BASIC encoding/decoding.
- `src/pascal/tests/` — FPCUnit library test suite (`tests.lpi`).
- `DAI/` — sample working files, archive area, and font ROM.
- `docs/` — user manual and screenshots.

## License

AGPL-3.0-or-later; see `LICENSE`.

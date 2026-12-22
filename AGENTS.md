# AGENTS.md

Free Pascal / Lazarus tools for converting DAI computer files (segments, graphics, audio, BASIC). User docs: `docs/Manual.md`.

## Build

Projects live in `src/pascal/main`:

```sh
cd src/pascal/main
lazbuild DTcli.lpi      # CLI (LCLBase)
lazbuild DAITools.lpi   # GUI (LCL)
lazbuild --build-mode=Debug DTcli.lpi
```

- Build modes are `Default`, `Debug`, and `Release` for the main projects; the `tests` project currently has a `Default` build mode.
- `.lpi` targets and unit output use `$Env(BUILD_PATH)`; with it unset, artifacts go to `src/pascal/main/DAI-Tools/` (`DTcli`, `DAITools`, `lib/x86_64-linux/`) and `src/pascal/tests/tests/` (`tests`). Those output directories are not gitignored—do not commit them.
- Library unit tests live in `src/pascal/tests/tests.lpi` (FPCUnit console runner):
  ```sh
  cd src/pascal/tests
  BUILD_PATH=/tmp/opencode/dai-build/ lazbuild tests.lpi
  /tmp/opencode/dai-build/tests/Default/tests --format=plain --all
  ```
  There is no CI or linter. Also verify CLI/GUI changes with `./DAI-Tools/DTcli -h` and conversions against sample files in `DAI/working/`.

## Layout

- `lib/libTools.pas`: core `RSegment` (64K DAI memory buffer) and helpers, dump parsing, `metadata.json` sidecar writing.
- `lib/libDAI.pas`: load/save entrypoints for all formats; uses the format units below. Errors are returned via `DAI_lastError()`.
- `lib/libGraph.pas`: fixed 16-color `DAI_PALETTE`, 352x264 visible screen constants, font loading (`DAI_initFont`). `libGraphFast.pas` and `libGraphFull.pas` render DAI frame buffers to PNG; `libGraphFrame.pas` encodes a 352x264 image into a DAI frame buffer.
- `lib/libImage.pas`: PNG loading, automatic stretch to 352x264, optional quantization/dithering.
- `lib/libAudio.pas`: DAI audio/WAV conversion.
- `lib/libBASIC.pas`: BASIC tokenizer/encoder/decoder (WIP). It `{$include}`s `lib/basic_tokens.inc` and `lib/basic_formats.inc`; edit those files, not a separate unit. `lib/libDAIMath.pas` implements DAI floating-point formats.
- `gui/uFilters.pas`: registry of all load/save filters (`LOAD_FILTERS`, `SAVE_FILTERS`). Add new formats here and expose the loader/saver from `libDAI.pas`; filter lookup uses display names, not extensions (spaces become `_`). `FONT_PATHNAME` is defined here.

## Gotchas

- Passing `save_type` to `DTcli` uses the filter display name with spaces replaced by underscores (e.g. `PNG_(full)`, `DAI_(bin)`, `DAI_(basic)`, `BAS`), as shown by `DTcli --help`. Use `-t` for input type (extension or display name).
- `DTcli` writes a `metadata.json` next to the output (keyed by segment name) and overwrites it per invocation.
- Source contains Windows-style `\` path separators in places (`DTcli.lpr`, `FMain.pas`, `uFilters.pas`). On Linux, directory-qualified CLI inputs and the GUI font lookup (`DAI\ROMS\nch.bin`) will not resolve as written; run with bare filenames or fix separators when touching those paths.
- GUI paths (`DAI/working`, `DAI/archive`, `DAI/ROMS/nch.bin`) are resolved relative to the executable, not the repo root.

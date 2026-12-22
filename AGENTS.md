# AGENTS.md

Free Pascal / Lazarus tools for converting DAI computer files (segments, graphics, audio, BASIC). User docs: `docs/Manual.md`.

## Build

Projects live in `src/pascal/main`:

```sh
cd src/pascal/main
lazbuild DTcli.lpi      # CLI (LCLBase) -> DTcli/Default/DTcli
lazbuild DAITools.lpi   # GUI (LCL)    -> DAITools/Default/DAITools
lazbuild --build-mode=Debug DTcli.lpi
```

- Build modes are `Default`, `Debug`, and `Release` for the main projects; the `tests` project only has `Default`. `src/DAI-Tools.lpg` groups all three projects.
- Output paths use `$Env(BUILD_PATH)`: `Default` builds to `<BUILD_PATH><Project>/Default/<Project>` (with it unset: `src/pascal/main/<Project>/Default/<Project>`); `Debug`/`Release` override the target to `<BUILD_PATH>DAI-Tools/<Project>`. README's claim that all artifacts go to `DAI-Tools/` is stale for `Default`.
- `src/pascal/main/DAITools` and `DTcli` are gitignored, but `src/pascal/tests/tests/` and `src/pascal/main/DAI-Tools/` are not. Never commit build artifacts.
- Library unit tests live in `src/pascal/tests/tests.lpi` (FPCUnit console runner):
  ```sh
  cd src/pascal/tests
  BUILD_PATH=/tmp/opencode/dai-build/ lazbuild tests.lpi
  /tmp/opencode/dai-build/tests/Default/tests --format=plain --all
  ```
  Run a subset with `--suite=TLibDAITest` or `--suite=TLibDAITest.TestBinAndSBinRoundTrip`; `--list` lists suites/tests. Tests use temporary files and need no sample fixtures.
- There is no CI or linter. Also verify CLI/GUI changes with `./DTcli/Default/DTcli --help` and conversions against sample files in `DAI/working/`.

## Layout

- `lib/libTools.pas`: core `RSegment` (64K DAI memory buffer) and helpers, dump parsing, `metadata.json` read/write.
- `lib/libDAI.pas`: load/save entrypoints for all formats; uses the format units below. Errors are returned via `DAI_lastError()`.
- `lib/libGraph.pas`: fixed 16-color `DAI_PALETTE`, 352x264 visible screen constants, font loading (`DAI_initFont`). `libGraphFast.pas` and `libGraphFull.pas` render DAI frame buffers to images; `libGraphFrame.pas` encodes a 352x264 image into a DAI frame buffer.
- `lib/libImage.pas`: PNG loading, automatic stretch to 352x264, optional quantization/dithering.
- `lib/libAudio.pas`: DAI audio/WAV conversion.
- `lib/libBASIC.pas`: BASIC tokenizer/encoder/decoder (WIP). It `{$include}`s `lib/basic_tokens.inc` and `lib/basic_formats.inc`; edit those files, not a separate unit. `lib/libDAIMath.pas` implements DAI floating-point formats.
- `gui/uFilters.pas`: registry of all load/save filters (`LOAD_FILTERS`, `SAVE_FILTERS`) and `FONT_PATHNAME`. Add new formats here and expose the loader/saver from `libDAI.pas`. Lookup matches `displayName` case-insensitively with `_` converted to spaces (numeric indices also accepted), not the `ext` field; CLI input extension auto-detection uses this same lookup, so keep new input filters' `ext` equal to their display name. `DTcli.lpr` owns CLI commands/options; `gui/FMain.pas` owns GUI conversion/preview.

## Gotchas

- `DTcli` `save_type` uses the output filter display name with spaces replaced by `_` (e.g. `PNG_(full)`, `DAI_(bin)`, `DAI_(basic)`, `BAS`), as shown by `DTcli --help`. `-t` uses the same input filter display-name lookup.
- `DTcli` writes `<outdir>/metadata.json` after each output, updating the entry keyed by segment name (fallback `segment`; the dump loader resets `Name`, so dump inputs use `segment`). Existing keys/entries in the file are preserved unless the key collides.
- `DTcli` avoids overwriting existing output files by adding `.001`, `.002`, etc.; multiple inputs with one explicit `-o` filename get `.000`, `.001`, ... suffixes.
- GUI paths (`DAI/working`, `DAI/archive`, `DAI/ROMS/nch.bin` and fallbacks in `FONT_PATHNAME`) are resolved relative to the `DAITools` executable, not the repo root. Copy or link `DAI/` beside the binary before running it.

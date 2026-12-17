# Development

## Requirements

- .NET SDK pinned by `global.json` (currently 10.0.405,
  `rollForward: latestFeature`).

## Build and test

```bash
dotnet build          # must be 0 warnings / 0 errors
dotnet test           # xUnit, runs offline
```

The CI workflow (`.github/workflows/build-and-test.yml`) runs the same
two commands; the build treats warnings as errors, so keep them at zero.

## Repo layout

```
src/FsPdf/
  Pdf.fs            PdfObject model, xref/trailer writing, zlib, validation
  Instructions.fs   content-stream operator DU + serialization
  Layout.fs         Media, Page, Catalog, DocInfo, PdfFile, resources
  Document.fs       high-level blocks -> paginated pages -> PdfFile
  Afm.fs            Adobe Font Metrics parsing, measureString, wrapString
  TrueType.fs       minimal TrueType parser for embedded font metrics
  Shapes.fs         rectange / triangle / circle / Holiday.candle
tests/FsPdf.Tests/
  Tests.fs          main suite (wrap, shapes, pagination, DSL)
  RobustnessTests.fs  validation, compression, metadata, fonts
afm/                base-14 AFM files embedded as resources
docs/               you are here
```

## Conventions

- **TDD**: failing test first, then the minimal implementation, one
  commit per increment.
- **Zero-warning gate**: `dotnet build` clean before committing.
- The library targets **.NET Standard 2.0** for maximum host
  compatibility; tests target net10.0.
- Public API additions need XML doc comments where the surrounding file
  uses them.

## Adding documentation

Docs live in `docs/` as Markdown and are linked from `docs/README.md`.
Keep examples copy-pasteable against the current source — if you change
the API, update the matching guide in the same PR.
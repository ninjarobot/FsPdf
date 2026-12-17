# FsPdf Documentation

FsPdf builds PDF files from pure F# — no native dependencies, no renderer,
just structured data that gets serialized to PDF syntax. It targets
.NET Standard 2.0, so anything that runs .NET can produce PDFs.

## Which level should I work at?

FsPdf is layered. Pick the layer that matches the job:

| Layer | Module | Use it when… |
|---|---|---|
| Document | `FsPdf.Document` | You have paragraphs and page breaks and want pagination, word wrap, and margins handled for you. |
| Layout | `FsPdf.Layout` | You are composing `Page`s yourself: page records, media sizes, page layouts, document metadata. |
| Instructions | `FsPdf.Instructions` | You want typed PDF content-stream operators (move, line, curve, color, text). |
| Objects | `FsPdf.PdfObject` | You are building or writing raw PDF indirect objects, streams, xref tables. |

Most applications should use the **Document** layer (`Document.toDocument`)
and drop to the lower layers only for custom drawing.

## Guides

- [Quick start](quick-start.md) — a complete, runnable document in 30 lines.
- [Document layer](document-layer.md) — paragraphs, pagination, metadata, page layouts.
- [Fonts](fonts.md) — Type1 base-14 fonts, embedded TrueType fonts, metrics, and word wrap.
- [Shapes and drawing](shapes.md) — rectangles, triangles, circles, and raw instructions.
- [Writing PDFs](writing-pdf.md) — how the file is serialized, validation, compression, determinism.
- [Development](development.md) — build, test, repo layout, and contribution rules.

## Example

```fsharp
open FsPdf
open FsPdf.Layout
open FsPdf.Document
open FsPdf.Afm

let blocks =
    [ TextParagraph (Paragraph.text "Hello, FsPdf" { Name = "Helvetica"; Size = 24. } "F1" 28.)
      PageBreak
      TextParagraph (Paragraph.text "This page exists because pagination works." { Name = "Helvetica"; Size = 12. } "F1" 16.) ]

let pdf = Document.toDocument embeddedFontMetrics PageSettings.letter blocks

use stream = System.IO.File.Create ("hello.pdf")
PdfObject.buildPdf stream (PdfFile.build pdf)
```
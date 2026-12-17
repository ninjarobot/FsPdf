# Quick Start

FsPdf produces PDF files with zero dependencies beyond a .NET runtime.
Add the package:

```xml
<PackageReference Include="FsPdf" Version="*" />
```

## A complete document

```fsharp
open FsPdf
open FsPdf.Layout
open FsPdf.Document
open FsPdf.Afm

// 1. Describe your content as blocks.
let font = { Name = "Helvetica"; Size = 12. }
let blocks =
    [ TextParagraph (Paragraph.text "Annual Report" { font with Size = 24. } "F1" 28.)
      TextParagraph (Paragraph.text "This paragraph wraps and paginates automatically." font "F1" 16.)
      PageBreak
      TextParagraph (Paragraph.text "Second page." font "F1" 16.) ]

// 2. Convert blocks to a document (pagination, word wrap, margins).
let pdf = Document.toDocument embeddedFontMetrics PageSettings.letter blocks

// 3. Build and write the file.
use stream = System.IO.File.Create ("report.pdf")
PdfObject.buildPdf stream (PdfFile.build pdf)
```

`report.pdf` now contains two pages. That's the whole API at the common
case. The rest of the documentation covers the pieces when you need them.

## The pipeline in one picture

```
ContentBlock list            what you have: text, page breaks
  -> Document.toDocument     pagination + word wrap + margins
  -> PdfFile                Catalog, Info, pages
  -> PdfFile.build          validated indirect-object list (1..N contiguous)
  -> PdfObject.buildPdf      preamble, xref table, trailer, %%EOF
```

## Units

Everything in PDF land is points: 72 points = 1 inch. Letter paper is
612 x 792 points. The PDF coordinate origin is the **bottom-left** of the
page, and Y grows upward — so text near the top of the page has a large
Y value. The Document layer handles this for you; the instruction layer
does not.

## Next steps

- [Document layer](document-layer.md) for metadata, A4, custom page sizes.
- [Fonts](fonts.md) when you need embedded fonts or non-base-14 type.
- [Shapes and drawing](shapes.md) when you need graphics, not just text.
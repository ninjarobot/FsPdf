# Document Layer

`FsPdf.Document` is the high-level API: you supply paragraphs and page
breaks, it handles word wrapping, pagination, margins, and font resource
registration.

## Page settings

`PageSettings` bundles a `Media` size with four margins in points:

```fsharp
// Built-in presets: 1-inch margins.
Document.PageSettings.letter
Document.PageSettings.a4

// Custom: A5 landscape with 0.5-inch margins.
let settings =
    { Media = Layout.A5
      TopMargin = 36.; BottomMargin = 36.
      LeftMargin = 36.; RightMargin = 36. }
```

`Media` covers Letter, Legal, Ledger, Tabloid, Executive, A0–A8, and
`Custom (width, height)` in points.

## Paragraphs

A `Paragraph` is text plus font plus line spacing (leading):

```fsharp
open FsPdf.Document

// Type1 (viewer-resident) font:
Paragraph.text "Hello" { Name = "Helvetica"; Size = 12. } "F1" 16.

// Embedded TrueType font:
let font = EmbeddedFont.fromFile "fonts/DejaVuSans.ttf"
Paragraph.embedded "Bonjour" font "F1" 16.
```

The `FontKey` (e.g. `"F1"`) is the resource name the page will expose to
the PDF viewer. It only has to be unique within a page.

`Leading` is the line spacing in points — keep it at least as large as
the font size or lines will overlap.

## Content blocks

`ContentBlock` has two cases:

- `TextParagraph of Paragraph` — wrapped to the text width, split across
  pages as needed.
- `PageBreak` — forces the next content onto a new page.

## Turning blocks into a document

```fsharp
// No metadata, single-page viewer layout:
let pdf = Document.toDocument fontMetrics settings blocks

// With metadata and a viewer page layout:
let info =
    { Title = Some "Annual Report"
      Subject = Some "FY 2026"
      Keywords = [ "report"; "finance" ]
      Author = Some "Finance"
      Creator = Some "MyApp"
      Producer = None }
let pdf =
    Document.toDocumentWithInfo fontMetrics settings blocks (Some info) PageLayout.OneColumn
```

`fontMetrics` is the `IDictionary<string, FontMetric>` used to measure
text for wrapping. `FsPdf.Afm.embeddedFontMetrics` ships AFM metrics for
the base-14 fonts; see [Fonts](fonts.md).

`PageLayout` maps to the PDF `/PageLayout` catalog entry, telling viewers
how to open the document: `SinglePage` (default), `OneColumn`,
`TwoColumnLeft/Right`, `TwoPageLeft/Right`.

## What paginate does for you

`Document.paginate` (called by `toDocument`) walks the blocks and:

1. Wraps each paragraph's text to `page width - left margin - right margin`
   using the font metrics.
2. Flows lines down the page in `leading` increments, breaking to a new
   page when the bottom margin is reached.
3. Registers each paragraph's font resource on every page that uses it.
4. Adds one leading of space between consecutive paragraphs.

The resulting `Page list` can also be used directly in a `Catalog` if you
want to control page records by hand.

## Gotchas

- Coordinates in the lower layers are bottom-left origin, Y-up. The
  Document layer emits absolute positions, so you never think about this —
  unless you drop to `Instructions`.
- Embedded fonts are embedded once per distinct resource key across the
  whole file; `PdfFile.build` dedupes them.
- `toDocumentWithInfo` only writes metadata fields that are set (Some).
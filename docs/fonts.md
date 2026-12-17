# Fonts

FsPdf supports two font strategies:

1. **Type1 base-14 fonts** — Helvetica, Times-Roman, Courier, Symbol,
   ZapfDingbats. Not embedded; every PDF viewer has them.
2. **Embedded TrueType** — any .ttf (or TrueType-outline .otf) embedded
   into the file, so the document renders identically everywhere.

## Type1 base-14 fonts

Reference a base-14 font by PostScript name when building a paragraph or
page resources:

```fsharp
let font = { Name = "Helvetica"; Size = 12. }   // or "Times-Roman", "Courier-Bold", ...
```

`FsPdf.Afm.embeddedFontMetrics` is a dictionary of `FontMetric` values
parsed from AFM files bundled as embedded resources — one per base-14
font. Use it wherever the API asks for font metrics (word wrap, measuring):

```fsharp
open FsPdf.Afm
let metrics = embeddedFontMetrics           // IDictionary<string, FontMetric>
let width = measureString metrics font "hello world"
```

`measureString` sums per-character widths (in 1/1000 em) scaled by the
font size. Unknown characters fall back to an estimate of 0.6 × size.

## Embedded TrueType fonts

Load a font, then use it in paragraphs:

```fsharp
open FsPdf.Document
open FsPdf.Layout

let font = EmbeddedFont.fromFile "fonts/DejaVuSans.ttf"
// or: EmbeddedFont.fromBytes bytes / EmbeddedFont.fromStream stream

let para = Paragraph.embedded "Grüße aus F#" font "F1" 16.
let pdf = Document.toDocument embeddedFontMetrics PageSettings.a4 [ TextParagraph para ]
```

What happens under the hood (`PdfFile.build`):

- Each distinct embedded font becomes three indirect objects: a Font
  dictionary (`/Subtype /TrueType`, `/Encoding /WinAnsiEncoding`, widths
  for characters 32–255), a FontDescriptor, and a `/FlateDecode`
  compressed FontFile2 stream holding the raw font bytes.
- Fonts are deduped by resource key across all pages.

### Encoding limits of embedded fonts

Embedded TrueType fonts in FsPdf use **WinAnsiEncoding** and ship widths
for codes 32–255 only. Text outside that range (e.g. CJK) will not render
until wider encoding support lands. Stick to Latin-1-range characters.

## Word wrap and metrics

`Afm.wrapString` does the wrapping:

```fsharp
use reader = new System.IO.StringReader longText
let lines = wrapString metrics font maxWidth reader   // seq<string>
```

- Breaks only at whitespace between words (left-aligned).
- A single word wider than `maxWidth` is hard-broken across lines — no
  characters are lost and no empty lines are produced.
- Width measurement uses the font's char metrics when available, else the
  0.6 × size estimate.

You can also load your own AFM metrics for a non-embedded Type1 font:

```fsharp
let metrics = Afm.loadFontMetrics "path/to/SomeFont.afm"
```

`loadFontMetrics` returns an empty sequence for a missing file rather
than throwing — check existence if that matters to you.

## Rules of thumb

- Using a font that viewers may not have? Embed it.
- Want the smallest, fastest file? Use base-14.
- Leading smaller than font size causes overlapping lines — keep
  `leading >= size`.
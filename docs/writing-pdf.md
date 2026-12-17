# Writing PDFs

This page covers the low end of the stack: how FsPdf turns data into
bytes, and the guarantees it enforces.

## The object model (`FsPdf.PdfObject`)

`PdfObject` mirrors PDF's syntax:

```fsharp
type PdfObject =
    | PName of string                      // /Name
    | PInteger of int                       // 42
    | PReal of float                         // 3.14 (invariant culture)
    | PString of string                      // (escaped)
    | PReference of Object:int * Generation:int   // 7 0 R
    | PArray of PdfObject list               // [ ... ]
    | PDictionary of Map<string, PdfObject>  // << /Key value ... >>
    | PStream of Map<string, PdfObject> * byte array
    | PIndObj of Object:int * Generation:int * PdfObject
```

You normally only build `PIndObj` values at this level — everything else
comes from `PdfFile.build`.

## Building and writing

The normal path:

```fsharp
let objects = PdfFile.build pdfFile     // validated PIndObj list
PdfObject.buildPdf stream objects       // writes the whole file
```

`PdfFile.build` assigns object numbers in a fixed layout — catalog (1),
page tree (2), then embedded font object triples (3k, 3k+1, 3k+2), then
page/content pairs, then the optional info dictionary — and validates the
result:

- every number is a `PIndObj`,
- object numbers form the contiguous range 1..N,
- no duplicates, at least one object.

This validation exists because a broken xref table is the most common way
to emit a corrupt PDF. `PdfObject.validateObjects` is public if you build
objects yourself.

## File structure (`PdfObject.writePdf`)

`writePdf` writes, in order:

1. `%PDF-1.7` preamble plus a binary comment line (marks the file as
   binary so transfer tools don't mangle it).
2. Each indirect object, recording byte offsets as it goes.
3. The xref table — entries 0..size-1; missing object numbers are written
   as free entries so the table always matches `/Size`.
4. The trailer: `/Root`, `/Size`, `/ID`, optional `/Info`, then
   `startxref` and `%%EOF`.

`buildPdf` additionally detects the info dictionary (a top-level
dictionary object containing `/Title` or `/Producer`) and wires the
trailer `/Info` reference for you.

## Compression

Content streams and embedded font files are compressed with
`PdfObject.compressedStream`, which produces proper zlib (RFC 1950)
format: a 2-byte header and Adler-32 trailer around raw DEFLATE — the
format `/FlateDecode` expects. `/Length` reports the **compressed** size,
`/Length1` (font streams) the original. The pure-F# zlib wrapper is
`PdfObject.deflatedZlib`.

## Deterministic output and /ID

The trailer `/ID` is a 16-byte MD5 identity:

- `PdfObject.defaultIdBytes ()` derives it from the current UTC time —
  different every run.
- `PdfObject.makeIdBytes seed` derives it deterministically from a seed
  string — useful for tests that want byte-stable output, or for
  deduplicating identical documents.

`writePdf` takes the ID explicitly; `buildPdf` uses the time-based one.

## Gotchas

- Object numbers must be contiguous 1..N. If you hand-roll objects, run
  `validateObjects` before `writePdf` or your xref will lie.
- `PString` escapes `\`, `(`, `)` — same escaping the content-stream
  writer applies to `ShowText`.
- Reals are formatted with the invariant culture, so builds don't depend
  on the machine's locale.
- The output is PDF 1.7 with a classic (non-cross-reference-stream) xref
  table. Every reasonable viewer reads it.
# Shapes and Drawing

Drawing in FsPdf is just instruction lists. A shape helper returns
`Instructions list`; you can concatenate them, position them, or write
your own from raw operators.

## Coordinate system

PDF's user space has its origin at the **bottom-left** of the page and Y
grows **upward**. Letter is 612 wide × 792 tall in points. There is no
"top" in raw coordinates — if you're used to screen coordinates, flip
Y: `y_pdf = pageHeight - y_screen`.

## Shape helpers (`FsPdf.Shapes`)

```fsharp
open FsPdf.Shapes

let blue = System.Drawing.Color.SteelBlue
let black = (System.Drawing.Color.Black, 2.)   // (color, border width)

Shapes.rectange { x = 50.; y = 50. } { x = 200.; y = 150. } blue black
Shapes.triangle v1 v2 v3 blue black
Shapes.circle { x = 300.; y = 400. } 60. blue black
```

Notes:

- `rectange` is spelled that way in the source (historical typo kept for
  compatibility). It takes bottom-left and top-right points.
- `circle` approximates the circle with four cubic Béziers
  (the standard 0.5523 kappa factor) — visually indistinguishable.
- `Shapes.Holiday.candle` / `candleFlame` exist as a fun example of
  compound shapes built from curves.

All helpers take a fill `System.Drawing.Color` and a border tuple
`(color, width)` and return an `Instructions list`.

## Composing into a page

An instruction list becomes page content directly:

```fsharp
open FsPdf
open FsPdf.Layout

let page =
    { Resources = Map.empty |> Map.add "F1" (FontResource (Type1, "Helvetica"))
      Contents = Shapes.rectange a b blue black @ someTextInstructions
      MediaSize = Some Media.Letter }
```

Or let the Document layer paginate paragraphs and mix shapes into the
same content by building pages by hand at the Layout level.

## Raw instructions (`FsPdf.Instructions`)

The instruction DU maps 1:1 to PDF content-stream operators:

| Case | Operator |
|---|---|
| `Move`, `LineTo` | `m`, `l` |
| `Curve` | `c` (two control points + endpoint) |
| `ClosePath`, `Fill`, `Stroke`, `FillStroke`, `CloseFillStroke` | `h`, `F`, `S`, `B`, `b` |
| `Width` | `w` |
| `GrayStroke` / `GrayFill` | `G`, `g` |
| `RGBStroke` / `RGBFill` | `RG`, `rg` (components 0–1) |
| `Translate`, `Scale`, `Rotate` | `cm` |
| `PushGraphicsState` / `PopGraphicsState` | `q`, `Q` |
| `BeginText` / `EndText` | `BT`, `ET` |
| `FontSize`, `Leading`, `NextLineTranslate`, `NextLine` | `Tf`, `TL`, `Td`, `T*` |
| `ShowText` | `Tj` (escaping handled for you) |

Two details worth knowing:

- `ShowText` escapes backslashes and parentheses automatically, and text
  is written as UTF-8 bytes in the content stream.
- `Rotate` emits a full 2×2 rotation matrix in one `cm`; `Translate` and
  `Scale` each emit their own `cm` — don't rely on them composing.

## Colors

RGB components are floats in 0–1. Helpers convert `System.Drawing.Color`
(0–255 bytes) via `Instructions.toRGBFill` / `toRGBStroke`.
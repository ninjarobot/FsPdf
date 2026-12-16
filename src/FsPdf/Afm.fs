namespace FsPdf

/// Working with Adobe Font Metrics Files
module Afm =

    type Font = {
        Name : string // name of font
        Size : float // size in points
    }
    
    type CharMetric = {
        Code : int
        /// width in 1/1000 of point size
        Width : float
        Name : string
    }
    
    type FontMetric = {
        FontName: string
        CharMetrics : System.Collections.Generic.IDictionary<int, CharMetric>
    }
    
    let parseFontMetric (line:string) =
        
        let defaultCharMetrics =
            {
                Code = 0
                Width = 0.
                Name = ""
            }
        
        let segment (cm:CharMetric) (s:string) =
            let s = s.Trim ()
            if s.StartsWith "C" then
                { cm with Code = s.Substring 2 |> int }
            elif s.StartsWith "WX" then
                { cm with Width = s.Substring 3 |> float }
            elif s.StartsWith "N" then
                { cm with Name = s.Substring 2 }
            else
                cm
        
        line.Split(';') |> Seq.fold segment defaultCharMetrics
    
    let loadFontMetrics (path:string) =
        if System.IO.File.Exists path then
            System.IO.File.ReadAllLines path |> Seq.ofArray
            |> Seq.skipWhile (fun line -> not (line.StartsWith "StartCharMetrics"))
            |> Seq.skip 1
            |> Seq.takeWhile (fun line -> not (line.StartsWith "EndCharMetrics"))
            |> Seq.map parseFontMetric
        else
            Seq.empty
    
    let embeddedFontMetrics =
        let assm = System.Reflection.Assembly.GetExecutingAssembly ()
        let resources = assm.GetManifestResourceNames();
        resources
        |> Array.filter (fun name -> name.EndsWith (".afm"))
        |> Array.map (fun name ->
            use stream = assm.GetManifestResourceStream (name)
            let charMetrics =
                seq {
                    use reader = new System.IO.StreamReader (stream)
                    while not (reader.EndOfStream) do
                        yield reader.ReadLine ()
                }
                |> Seq.skipWhile (fun line -> not (line.StartsWith "StartCharMetrics"))
                |> Seq.skip 1
                |> Seq.takeWhile (fun line -> not (line.StartsWith "EndCharMetrics"))
                |> Seq.map parseFontMetric
            {
                FontName = name.Split('.').[1] // get name from embedded resource file
                CharMetrics = charMetrics |> Seq.map (fun cm -> cm.Code, cm) |> dict
            }
        )
        |> Array.map (fun fm -> fm.FontName, fm) |> dict
    
    let charWidth (charMetrics:System.Collections.Generic.IDictionary<int, CharMetric>) (f:Font) (charCode:char) =
        charCode |> int |> charMetrics.TryGetValue |> function
        | true, charMetric -> f.Size * charMetric.Width / 1000.
        | _ -> 0.6 * f.Size // we don't have the metric, so this is a workable estimate
    
    /// Measures a string of text based on the font metrics provided.
    let measureString (fontMetrics:System.Collections.Generic.IDictionary<string, FontMetric>) (f:Font) (s:string) =
        let charMetrics =
            fontMetrics.TryGetValue f.Name |> function
            | true, fontMetric -> fontMetric.CharMetrics
            | false, _ -> [] |> dict // we have no char metrics for this font
        s |> Seq.fold (fun total c -> total + (charWidth charMetrics f c)) 0.
    
    /// Reads lines from a string reader, wrapping them when they reach the specified maximum width.
    /// Words are only broken at whitespace boundaries; a single word wider than maxwidth is
    /// hard-broken across consecutive lines (no empty lines, no characters lost).
    let wrapString (fontMetrics:System.Collections.Generic.IDictionary<string, FontMetric>) (f:Font) (maxwidth:float) (reader:System.IO.StringReader) =
        let charMetrics =
            fontMetrics.TryGetValue f.Name |> function
            | true, fontMetric -> fontMetric.CharMetrics
            | false, _ -> [] |> dict // we have no char metrics for this font
        let lines = System.Collections.Generic.List<string>()
        let line = System.Text.StringBuilder ()
        let mutable lineWidth = 0.
        let word = System.Text.StringBuilder ()
        let mutable wordWidth = 0.
        let flushLine () =
            let l = line.ToString ()
            lines.Add l |> ignore
            line.Clear () |> ignore
            lineWidth <- 0.
        // Place a completed word on the current line; if it does not fit, emit the
        // current line and lay the word out on fresh line(s), hard-breaking it into
        // chunks of at most maxwidth when the word itself is too wide.
        let placeWord () =
            let w = word.ToString ()
            let wWidth = wordWidth
            word.Clear () |> ignore
            wordWidth <- 0.
            let fits = if line.Length > 0 then (lineWidth + 1. + wWidth) else wWidth
            if fits <= maxwidth then
                if line.Length > 0 then line.Append ' ' |> ignore
                line.Append w |> ignore
                lineWidth <- fits
            else
                if line.Length > 0 then flushLine ()
                let mutable i = 0
                while i < w.Length do
                    let cw = w.[i] |> charWidth charMetrics f
                    if line.Length > 0 && (lineWidth + cw) > maxwidth then
                        flushLine ()
                    line.Append w.[i] |> ignore
                    lineWidth <- lineWidth + cw
                    i <- i + 1
        let mutable eof = false
        while not eof do
            let c = reader.Peek ()
            if c < 0 then
                eof <- true
            else
                let ch = reader.Read () |> char
                if System.Char.IsWhiteSpace ch then
                    if word.Length > 0 then placeWord ()
                else
                    word.Append ch |> ignore
                    wordWidth <- wordWidth + (ch |> charWidth charMetrics f)
        if word.Length > 0 then placeWord ()
        if line.Length > 0 then flushLine ()
        seq { for l in lines do yield l }

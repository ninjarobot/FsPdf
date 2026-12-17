namespace FsPdf

type PdfObject =
    | PName of string
    | PInteger of int
    | PReal of float
    | PString of string
    | PReference of Object:int * Generation:int
    | PArray of PdfObject list
    | PDictionary of Map<string, PdfObject>
    | PStream of Map<string, PdfObject> * byte array
    | PIndObj of Object:int * Generation:int * PdfObject

type XRef =
    {
        Object:int
        Generation:int
        InUse : bool
        Offset: int64
    }

module PdfObject =

    let rec writeSource (writer:System.IO.StreamWriter) (xrefs:ResizeArray<XRef>) = function
        | PName n -> writer.Write (System.String.Format ("/{0}", n))
        | PInteger i -> writer.Write i
        | PReal f -> writer.Write (f.ToString("G", System.Globalization.CultureInfo.InvariantCulture))
        | PString s -> writer.Write (System.String.Format ("({0})", (s |> Instructions.escapeString)))
        | PReference (o, g) -> writer.Write (System.String.Format ("{0} {1} R", o, g))
        | PArray arr ->
            writer.Write "["
            arr |> List.iter (fun item ->
                writer.Write (" ")
                item |> writeSource writer xrefs
                writer.Write (" ")
            )
            writer.Write "]"
        | PDictionary d ->
            writer.Write "<<"
            writer.Write System.Environment.NewLine
            d |> Map.iter (fun name pdfObj ->
                writer.Write (System.String.Format("/{0} ", name))
                pdfObj |> writeSource writer xrefs
                writer.Write System.Environment.NewLine
            )
            writer.Write ">>"
        | PIndObj (i, g, pdfObject) ->
            writer.Flush()
            let newXref =
                {
                     Object = i
                     Generation = g
                     InUse = true
                     Offset = writer.BaseStream.Position
                }
            writer.Write (System.String.Format("{0} {1} obj", i, g))
            writer.Write System.Environment.NewLine
            pdfObject |> writeSource writer xrefs
            writer.Write "endobj"
            writer.Write System.Environment.NewLine
            xrefs.Add newXref
        | PStream (d, bytes) ->
            writer.Write "<<"
            writer.Write System.Environment.NewLine
            d |> Map.iter (fun name pdfObj ->
                writer.Write (System.String.Format("/{0} ", name))
                pdfObj |> writeSource writer xrefs
                writer.Write System.Environment.NewLine
            )
            writer.Write ">>"
            writer.Write System.Environment.NewLine
            writer.Write "stream"
            writer.Write System.Environment.NewLine
            writer.Flush ()
            writer.BaseStream.Write (bytes, 0, bytes.Length)
            writer.BaseStream.Flush ()
            writer.Write System.Environment.NewLine
            writer.Write ("endstream")
            writer.Write System.Environment.NewLine

    let writePreamble (writer:System.IO.StreamWriter) =
        writer.Write ("%PDF-1.7")
        writer.Write System.Environment.NewLine
        writer.Write ("%ᖴ♯│≻Ⲓ❤")
        writer.Write System.Environment.NewLine
        writer.Write System.Environment.NewLine

    /// Writes the xref table for object numbers 0..size-1. Objects present in
    /// xrefs get their real entry; missing numbers are written as free objects
    /// so the table always matches the trailer /Size even when the object list
    /// has gaps.
    let writeXrefSection (writer:System.IO.StreamWriter) (xrefs:ResizeArray<XRef>) (size:int) =
        writer.Write "xref"
        writer.Write System.Environment.NewLine
        writer.Write (System.String.Format ("{0} {1}", 0, size))
        writer.Write System.Environment.NewLine
        writer.Write ("0000000000")
        writer.Write (" ")
        writer.Write ("65535")
        writer.Write (" ")
        writer.Write "f"
        writer.Write System.Environment.NewLine
        let present = System.Collections.Generic.Dictionary<int, XRef> ()
        for xref in xrefs do present.[xref.Object] <- xref
        for objNum in 1 .. size - 1 do
            match present.TryGetValue objNum with
            | true, xref ->
                writer.Write (xref.Offset.ToString ("0000000000"))
                writer.Write (" ")
                writer.Write (xref.Generation.ToString ("00000"))
                writer.Write (" ")
                if xref.InUse then
                    writer.Write "n"
                else
                    writer.Write "f"
                writer.Write System.Environment.NewLine
            | _ ->
                writer.Write ("0000000000")
                writer.Write (" ")
                writer.Write "00000"
                writer.Write (" ")
                writer.Write "f"
                writer.Write System.Environment.NewLine
        writer.Write System.Environment.NewLine

    let private bytesToHex (bytes: byte array) : string =
        let hexDigits = "0123456789abcdef"
        let buf = System.Text.StringBuilder (bytes.Length * 2)
        for i in 0 .. bytes.Length - 1 do
            let v = int bytes.[i]
            buf.Append (hexDigits.[(v >>> 4) &&& 0xF]) |> ignore
            buf.Append (hexDigits.[v &&& 0xF]) |> ignore
        buf.ToString ()

    let writeTrailer (writer:System.IO.StreamWriter) (xrefStart:int64) (size:int) (idBytes:byte array) (info:PdfObject option) =
        let idText = bytesToHex idBytes
        let xrefs = ResizeArray<XRef>()
        let trailerEntries =
            [
                yield "Root", PReference (1, 0)
                yield "Size", PInteger size
                yield "ID", PArray [ PString (idText); PString (idText) ]
                match info with
                | Some i -> yield "Info", i
                | None -> ()
            ] |> Map.ofSeq
        writer.Write "trailer"
        writer.Write System.Environment.NewLine
        trailerEntries |> PDictionary |> writeSource writer xrefs
        writer.Write "startxref"
        writer.Write System.Environment.NewLine
        writer.Write (xrefStart |> string)
        writer.Write System.Environment.NewLine
        writer.Write "%%EOF"
        writer.Write System.Environment.NewLine

    /// Validates the indirect objects in a list: object numbers must be
    /// positive, generations non-negative, and object numbers unique.
    let private collectIndirectObjects (pdf:PdfObject list) =
        let objects = System.Collections.Generic.Dictionary<int, XRef> ()
        for p in pdf do
            match p with
            | PIndObj (i, g, _) ->
                if i < 1 then
                    invalidArg "pdf" (sprintf "Indirect object numbers start at 1; got %d." i)
                if g < 0 then
                    invalidArg "pdf" (sprintf "Generation numbers must be non-negative; got %d." g)
                if objects.ContainsKey i then
                    invalidArg "pdf" (sprintf "Duplicate object number %d." i)
                objects.[i] <- { Object = i; Generation = g; InUse = true; Offset = 0L }
            | _ -> ()
        if objects.Count = 0 then
            invalidArg "pdf" "A PDF needs at least one indirect object."
        objects

    /// Derives a 16-byte file identity for the trailer /ID entry from a seed
    /// string. Deterministic, so tests can pin it for byte-stable output.
    let makeIdBytes (seed: string) =
        use rng = System.Security.Cryptography.MD5.Create()
        rng.ComputeHash (System.Text.Encoding.UTF8.GetBytes seed)

    /// A time-based file identity (non-deterministic).
    let defaultIdBytes () =
        makeIdBytes (System.DateTime.UtcNow.ToString ("o"))

    /// Validates a list of indirect objects: object numbers must form the
    /// contiguous range 1..N with no gaps or duplicates. A broken xref table is
    /// the single most common way to emit a corrupted PDF, so we check this
    /// before any bytes are written (robustness gap #6 in PLAN.md).
    let validateObjects (objects: PdfObject list) =
        let numbers =
            objects
            |> List.map (function
                | PIndObj (i, _, _) -> i
                | _ ->
                    invalidArg "objects" "Every entry in the object list must be a PIndObj (an indirect object).")
        if numbers.Length = 0 then
            invalidArg "objects" "A PDF needs at least one indirect object."
        let actual = numbers |> List.sort
        let expected = [ for n in 1 .. numbers.Length -> n ]
        if not (List.forall2 (fun a e -> a = e) actual expected) then
            invalidArg "objects" (sprintf "Object numbers must form the contiguous range 1..N (got %d objects, but the numbers do not match 1..N)." numbers.Length)

    /// Compresses a byte array into zlib (RFC 1950) format — the format PDF
    /// /FlateDecode expects. .NET's <see cref="DeflateStream"/> emits raw DEFLATE
    /// (RFC 1951) with neither the 2-byte zlib header nor the 4-byte Adler-32
    /// trailer, so we add both here (robustness gap #8 in PLAN.md).
    let deflatedZlib (data: byte array) : byte array =
        use ms = new System.IO.MemoryStream()
        ms.WriteByte 0x78uy   // CMF: deflate, 32K window
        ms.WriteByte 0x9Cuy   // FLG: FCHECK so (CMF*256 + FLG) %% 31 == 0
        use ds =
            new System.IO.Compression.DeflateStream (
                ms, System.IO.Compression.CompressionLevel.Optimal, true)
        ds.Write (data, 0, data.Length)
        ds.Flush ()
        ds.Dispose ()        // finalize the DEFLATE stream (emits the end-of-block)
        let body = ms.ToArray ()
        // Adler-32 over the ORIGINAL (uncompressed) data, big-endian.
        let mutable a = 1u
        let mutable b = 0u
        for i in 0 .. data.Length - 1 do
            a <- (a + uint32 data.[i]) % 65521u
            b <- (b + a) % 65521u
        // zlib trailer: [high byte of b, low byte of b, high byte of a, low byte of a]
        let aHigh = byte (int (a >>> 8) &&& 0xFF)
        let aLow  = byte (int a &&& 0xFF)
        let bHigh = byte (int (b >>> 8) &&& 0xFF)
        let bLow  = byte (int b &&& 0xFF)
        Array.append body [| bHigh; bLow; aHigh; aLow |]

    /// Builds a /FlateDecode-compressed stream object. <paramref name="data"/> is
    /// compressed with zlib; <paramref name="extra"/> holds any additional stream
    /// dictionary entries (e.g. /Length1 for font streams). /Length always reports
    /// the compressed length, which is what the reader needs to stop reading.
    let compressedStream (data: byte array) (extra: (string * PdfObject) list) : PdfObject =
        let compressed = deflatedZlib data
        let dict =
            [ yield "Length", PInteger compressed.Length
              yield "Filter", PName "FlateDecode"
              for key, value in extra do
                  yield key, value ]
            |> Map.ofList
        PStream (dict, compressed)

    /// Writes a fully assembled list of indirect objects to a PDF file on the
    /// given stream.
    ///
    /// <param name="stream">The output stream.</param>
    /// <param name="objects">The indirect objects in file order. Object numbers
    /// must be contiguous 1..N — call <c>validateObjects</c> first.</param>
    /// <param name="idBytes">The 16-byte file identity for the trailer /ID entry.</param>
    /// <param name="info">The /Info value (a PReference to the info object), or
    /// None to omit the /Info trailer entry.</param>
    let writePdf
        (stream: System.IO.Stream)
        (objects: PdfObject list)
        (idBytes: byte array)
        (info: PdfObject option) =
        // Object 0 is the free-list head; objects 1..N occupy entries 1..N.
        let size = (List.length objects) + 1
        use writer = new System.IO.StreamWriter (stream, System.Text.Encoding.UTF8, 1024, true)
        writePreamble writer
        let xrefs = ResizeArray<XRef> ()
        objects |> List.iter (fun p -> p |> writeSource writer xrefs; writer.WriteLine ())
        writer.Flush ()
        let startxref = writer.BaseStream.Position
        writeXrefSection writer xrefs size
        writeTrailer writer startxref size idBytes info

    /// Builds and writes a complete PDF file from a list of indirect objects,
    /// validating object-number contiguity first and using a time-based /ID.
    /// The info dictionary (when present) is detected as the object whose value
    /// is a dictionary with /Title or /Producer, so callers need not compute the
    /// /Info reference separately.
    let buildPdf (stream: System.IO.Stream) (objects: PdfObject list) =
        validateObjects objects
        let infoRef =
            objects
            |> List.tryPick (function
                | PIndObj (n, _, PDictionary d) when d.ContainsKey "Title" || d.ContainsKey "Producer"
                    -> Some (PReference (n, 0))
                | _ -> None)
        writePdf stream objects (defaultIdBytes ()) infoRef

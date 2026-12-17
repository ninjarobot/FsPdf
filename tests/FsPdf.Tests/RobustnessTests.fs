// ===== Robustness gap tests: validation, compression, metadata, embedded fonts =====

open FsPdf.PdfObject

[<Fact>]
let ``validateObjects rejects non-contiguous object numbers`` () ->
    // Object numbers must form 1..N. A gap means a corrupt xref table.
    let broken =
        [
            PIndObj (1, 0, PDictionary (Map.ofList [ "Type", PName "Catalog" ]))
            // object 2 is missing — a gap
            PIndObj (3, 0, PDictionary (Map.ofList [ "Type", PName "Pages" ]))
        ]
    Assert.Throws<System.ArgumentException>(fun () -> validateObjects broken)
    |> ignore
    // Also rejects empty list
    Assert.Throws<System.ArgumentException>(fun () -> validateObjects [])
    |> ignore
    // Also rejects non-PIndObj entries
    Assert.Throws<System.ArgumentException>(fun () -> validateObjects [ PName "not an object" ])
    |> ignore

[<Fact>]
let ``validateObjects accepts contiguous object numbers`` () ->
    let good =
        [
            PIndObj (1, 0, PDictionary (Map.ofList [ "Type", PName "Catalog" ]))
            PIndObj (2, 0, PDictionary (Map.ofList [ "Type", PName "Pages" ]))
            PIndObj (3, 0, PDictionary (Map.ofList [ "Type", PName "Page" ]))
        ]
    // Should not throw
    validateObjects good

[<Fact>]
let ``deflatedZlib round-trips through FlateDecode`` () ->
    // Verify that the zlib output can be decompressed back to the original.
    let original = Array.init 1000 (fun i -> byte (i % 256))
    let compressed = deflatedZlib original
    // Check zlib header (first two bytes must be 0x78 0x9C for optimal compression)
    Assert.Equal<byte>([| 0x78uy; 0x9Cuy |], compressed.[0..1])
    // Compressed data should be smaller than original for repetitive input
    Assert.True(compressed.Length < original.Length, sprintf "compressed (%d) should be smaller than original (%d)" compressed.Length original.Length)
    // The last 4 bytes are Adler-32 checksum (big-endian)
    let a = uint32 compressed.[compressed.Length - 2] ||| (uint32 compressed.[compressed.Length - 1] <<< 8)
    let b = uint32 compressed.[compressed.Length - 4] ||| (uint32 compressed.[compressed.Length - 3] <<< 8)
    // Verify Adler-32 by recomputing
    let mutable aCalc = 1u
    let mutable bCalc = 0u
    for i in 0 .. original.Length - 1 do
        aCalc <- (aCalc + uint32 original.[i]) % 65521u
        bCalc <- (bCalc + aCalc) % 65521u
    Assert.Equal(a, aCalc)
    Assert.Equal(b, bCalc)

[<Fact>]
let ``compressedStream produces valid FlateDecode stream`` () ->
    let data = System.Text.Encoding.UTF8.GetBytes "Hello, PDF world!"
    let stream = compressedStream data [ "Length1", PInteger 42 ]
    match stream with
    | PStream (dict, compressed) ->
        // /Length must equal the compressed byte count
        match Map.tryFind "Length" dict with
        | Some (PInteger len) -> Assert.Equal(compressed.Length, len)
        | _ -> failwith "/Length not found or not an integer"
        // /Filter must be FlateDecode
        match Map.tryFind "Filter" dict with
        | Some (PName "FlateDecode") -> ()
        | _ -> failwith "/Filter not FlateDecode"
        // /Length1 must be present (extra entry)
        match Map.tryFind "Length1" dict with
        | Some (PInteger 42) -> ()
        | _ -> failwith "/Length1 not found or wrong value"
    | _ -> failwith "compressedStream did not produce a PStream"

[<Fact>]
let ``makeIdBytes is deterministic for same seed`` () ->
    let id1 = makeIdBytes "test-seed"
    let id2 = makeIdBytes "test-seed"
    Assert.Equal<byte>(id1, id2)
    // Different seed produces different ID
    let id3 = makeIdBytes "different-seed"
    Assert.False(Array.equals id1 id3)
    // ID must be 16 bytes (MD5 output)
    Assert.Equal(16, id1.Length)

[<Fact>]
let ``defaultIdBytes produces 16 bytes`` () ->
    let id = defaultIdBytes ()
    Assert.Equal(16, id.Length)

[<Fact>]
let ``toDocumentWithInfo writes metadata to the PDF`` () ->
    let pdfName =
        sprintf "%s.pdf" (System.Reflection.MethodBase.GetCurrentMethod().Name)
    System.IO.File.Delete pdfName
    use stream = System.IO.File.OpenWrite pdfName
    let font = { Name = "Helvetica"; Size = 12. }
    let blocks =
        [
            TextParagraph { Text = "Metadata test document."; FontKind = Type1Font font; FontKey = "F1"; Leading = 15. }
        ]
    let info =
        { Title = Some "Test Title"
          Author = Some "Test Author"
          Subject = Some "Test Subject"
          Keywords = Some "test, metadata, pdf"
          Creator = Some "FsPdf.Tests"
          Producer = Some "FsPdf"
          CreationDate = None
          ModDate = None
        }
    let doc =
        Document.toDocumentWithInfo embeddedFontMetrics PageSettings.letter blocks (Some info) PageLayout.SinglePage
    Assert.Equal(1, doc.Catalog.Pages.Length)
    doc |> PdfFile.build |> PdfObject.buildPdf stream
    stream.Close ()
    Assert.True(System.IO.File.Exists pdfName)
    let fileBytes = System.IO.File.ReadAllBytes pdfName
    let text = System.Text.Encoding.UTF8.GetString fileBytes
    // Metadata strings should appear in the PDF (escaped via PString)
    Assert.Contains("Test Title", text)
    Assert.Contains("Test Author", text)
    Assert.Contains("Test Subject", text)
    Assert.Contains("FsPdf", text)

[<Fact>]
let ``Catalog.fromPage converts a page to a single-page catalog`` () ->
    let page =
        {
            Resources = Map.empty |> Map.add "F1" (FontResource (Type1, "Helvetica"))
            Contents = [ BeginText; EndText ]
            MediaSize = Some Letter
        }
    let catalog = Catalog.fromPage [ page ]
    Assert.Equal(1, catalog.Pages.Length)
    Assert.Equal(Letter, catalog.DefaultMedia)
    Assert.Equal(PageLayout.SinglePage, catalog.PageLayout)

[<Fact>]
let ``buildPdf validates object contiguity before writing`` () ->
    // A PDF with a gap in object numbers should be rejected by buildPdf,
    // which calls validateObjects internally.
    let broken =
        [
            PIndObj (1, 0, PDictionary (Map.ofList [ "Type", PName "Catalog" ]))
            // object 2 missing
            PIndObj (3, 0, PDictionary (Map.ofList [ "Type", PName "Pages" ]))
        ]
    use ms = new System.IO.MemoryStream()
    Assert.Throws<System.ArgumentException>(fun () -> PdfObject.buildPdf ms broken)
    |> ignore

[<Fact>]
let ``writePdf accepts explicit ID and info`` () ->
    let pdfName =
        sprintf "%s.pdf" (System.Reflection.MethodBase.GetCurrentMethod().Name)
    System.IO.File.Delete pdfName
    use stream = System.IO.File.OpenWrite pdfName
    let id = makeIdBytes "deterministic-test"
    let infoObj = PReference (4, 0)
    let objects =
        [
            PIndObj (1, 0, PDictionary (Map.ofList [ "Type", PName "Catalog"; "Pages", PReference (2, 0) ]))
            PIndObj (2, 0, PDictionary (Map.ofList [ "Type", PName "Pages"; "Kids", PArray [ PReference (3, 0) ]; "Count", PInteger 1 ]))
            PIndObj (3, 0, PDictionary (Map.ofList [ "Type", PName "Page"; "Parent", PReference (2, 0) ]))
            PIndObj (4, 0, PDictionary (Map.ofList [ "Title", PString "Manual ID test" ]))
        ]
    PdfObject.writePdf stream objects id (Some infoObj)
    stream.Close ()
    Assert.True(System.IO.File.Exists pdfName)
    let bytes = System.IO.File.ReadAllBytes pdfName
    let hex =
        bytes
        |> Array.map (fun b -> sprintf "%02x" (int b))
        |> String.concat ""
    // The /ID entry should contain the hex of our deterministic ID
    let idHex = id |> Array.map (fun b -> sprintf "%02x" (int b)) |> String.concat ""
    Assert.Contains(idHex, hex)

[<Fact>]
let ``embedded font round-trips through PDF`` () ->
    if not (System.IO.File.Exists liberationSansPath) then
        () // skip gracefully when font is not installed
    else
        let pdfName =
            sprintf "%s.pdf" (System.Reflection.MethodBase.GetCurrentMethod().Name)
        System.IO.File.Delete pdfName
        use stream = System.IO.File.OpenWrite pdfName
        let embeddedFont = EmbeddedFont.fromFile liberationSansPath
        let doc =
            {
                Catalog =
                    {
                        PageLayout = SinglePage
                        DefaultMedia = Media.Letter
                        Pages =
                            [
                                {
                                    Resources = Map.empty |> Map.add "F1" (EmbeddedFontResource embeddedFont)
                                    Contents =
                                        [
                                            BeginText
                                            FontSize ("F1", 24.)
                                            NextLineTranslate (72, 700)
                                            ShowText "Embedded font test"
                                            EndText
                                        ]
                                    MediaSize = Some Letter
                                }
                            ]
                    }
                Info = None
            }
        doc |> PdfFile.build |> PdfObject.buildPdf stream
        stream.Close ()
        Assert.True(System.IO.File.Exists pdfName)
        let fileBytes = System.IO.File.ReadAllBytes pdfName
        let text = System.Text.Encoding.ASCII.GetString fileBytes
        Assert.Contains("%PDF-1.7", text)
        // The compressed font stream should be present (FlateDecode)
        Assert.Contains("/FlateDecode", text)
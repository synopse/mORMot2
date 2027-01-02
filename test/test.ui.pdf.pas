/// regression tests for mormot.ui.pdf
// - this unit is a part of the Open Source Synopse mORMot framework 2,
// licensed under a MPL/GPL/LGPL three license - see LICENSE.md
unit test.ui.pdf;

interface

{$I ..\src\mormot.defines.inc}

{$ifdef HAS_UI_PDF} // VCL/LCL + Windows

uses
  classes,
  sysutils,
  types,
  mormot.core.base,
  mormot.core.buffers,
  mormot.core.os,
  mormot.core.test,
  mormot.core.unicode,
  mormot.core.text,
  mormot.lib.z,
  {$ifndef NO_USE_PDFSECURITY}
  mormot.crypt.core,
  {$endif NO_USE_PDFSECURITY}
  mormot.ui.pdf;

type
  /// regression tests for mormot.ui.pdf
  TTestUiPdf = class(TSynTestCase)
  protected
    procedure FontHashes(CodePage: integer);
  published
    procedure FontEmbeddingAndHashValidation;
    procedure MetafileRenderingAndOrientation;
    procedure SimplePDFCreation;
    procedure TextInsertion;
    procedure MultiplePages;
    procedure PDFMetadata;
    procedure UnicodeWidth;
    procedure EscapeBackspace;
    procedure EncryptedUnicodeString;
    procedure WinAnsiToUnicodeBlocks;
    procedure OutlineBeforePage;
    procedure AddFontKeepsIndexes;
    procedure NewDocDropsPage;
    procedure RasterFontCache;
    procedure NewDocRenewsKey;
    procedure NewDocEndsDirectSave;
    procedure CatalogGetters;
    procedure JpegColorSpace;
    procedure ZeroAdvanceMeasured;
    procedure ReducedFontChecksum;
    procedure BidiEmbeddingOrder;
    procedure EmfPlusClipRestored;
    procedure EmfPlusRestoreDepth;
    procedure EmfPlusNullPen;
    procedure EmfPlusViewportOrigin;
    procedure EmfPlusPlaybackOrder;
    procedure EmfPlusWindowOrigin;
    procedure EmfPlusRecordLayout;
    procedure EmfAlphaBlendOpaque;
    procedure EmfPolyPolylineOpen;
    procedure EmfRestoreDCDepth;
    procedure EmfScaledRotation;
    procedure EmfAnsiText;
    procedure EmfAnsiStockFont;
    procedure EmfStockCodePages;
    procedure EmfDIBitsKept;
    procedure EmfBitmapPixels;
    procedure EmfPrinterResZero;
    procedure ReducedFontSearchFields;
    procedure EmfRecordLayout;
    procedure EmfMirroredBoxes;
    procedure EmfClipRestoreDC;
    procedure EmfUnderlineClipped;
    procedure EmfNullPenLines;
    procedure EmfLineAfterEndedPath;
    procedure EmfTextInPath;
    procedure EmfStockFontMetrics;
    procedure EmfClipBoxes;
    procedure EmfWorldBoxes;
    procedure EmfBitmapBounds;
    procedure EmfEmptyClip;
    procedure EmfWorldRotation;
    procedure EmfWorldReflection;
    procedure IntegerCoordinates;
    procedure EncryptionAes256;
    procedure Pdf20File;
    procedure VersionAfterHeader;
    procedure PdfA1XrefTable;
    procedure WinAnsiUnhintedWidths;
  end;

implementation

uses
{$ifdef FPC}
  Windows,
  Graphics,
  mormot.ui.core,
  {$ifdef NO_USE_SYNGDIPLUS} jpeg {$else} mormot.ui.gdiplus {$endif},
  mormot.lib.gdiplus
{$else}
  {$ifdef NEEDVCLPREFIX}
  WinApi.Windows,
  VCL.Graphics,
  {$ifdef NO_USE_SYNGDIPLUS} jpeg {$else} mormot.ui.gdiplus {$endif},
  mormot.lib.gdiplus
  {$else}
  Windows,
  Graphics,
  {$ifdef NO_USE_SYNGDIPLUS} jpeg {$else} mormot.ui.gdiplus {$endif},
  mormot.lib.gdiplus
  {$endif NEEDVCLPREFIX}
{$endif FPC}
  ;

const
  FIXED_DATE = 40339.803675; // forced date to have the exact same Hash32 value

procedure TTestUiPdf.FontHashes(CodePage: integer);
var
  pdf: TPdfDocument;
  MS: TMemoryStream;
  i, y: integer;
  embed: boolean;
  h: cardinal;
  WS: SynUnicode;
const
  Hash: array[0 .. 5] of cardinal  = ( // depends on OS available font
    $8B40C230, $8DCCC22A, $753E2D40, $6870208B, $33E290AB, $17842091);
  Name: array[boolean] of PDFString = ('Arial', 'Helvetica');
begin
  MS := TMemoryStream.Create;
  pdf := TPdfDocument.Create(false, CodePage);
  try
    for embed := false to true do
    begin
      // no FIXED_DATE nor creator variation in hashed value
      pdf.Info.CreationDate := FIXED_DATE;
      pdf.Info.Data.PdfTextByName('Producer').Value := 'Synopse PDF engine';
      // draw something on the page
      pdf.StandardFontsReplace := embed;
      pdf.AddPage;
      pdf.Canvas.SetFont('arial', 10, []);
      CheckEqual(pdf.Canvas.Page.Font.Name, Name[embed]);
      y := 800;
      for i := 1 to 30 do
      begin
        pdf.Canvas.SetFont('Arial', 9 + i, []);
        Utf8ToSynUnicode(Make(['Texte accentue n.', i]), WS);
        PWordArray(WS)^[13] := 233;
        PWordArray(WS)^[16] := 176;
        pdf.Canvas.TextOutW(100, y, pointer(WS));
        dec(y, 9 + i);
      end;
      pdf.SaveToStream(MS, FIXED_DATE);
      h := Hash32(MS.Memory, PtrInt(MS.Position));
      CheckUtf8(IntegerScanExists(@Hash, length(Hash), h), '%=%',
        [Name[embed], CardinalToHexShort(h)]);
      if embed or
         (pdf.CharSet <> ANSI_CHARSET) then
        break; // StandardFontsReplace will work only with ANSI code page
      pdf.NewDoc;
      MS.Clear;
    end;
  finally
    pdf.Free;
    MS.Free;
  end;
end;

procedure TTestUiPdf.FontEmbeddingAndHashValidation;
const
  // system code page, western, and those where Arial has no such charset
  CODEPAGES: array[0..6] of integer = (0, 1252, 874, 932, 936, 949, 950);
var
  i: PtrInt;
begin
  for i := 0 to high(CODEPAGES) do
    FontHashes(CODEPAGES[i]);
end;

procedure TTestUiPdf.SimplePDFCreation;
var
  Pdf: TPdfDocument;
  PdfStream: TMemoryStream;
  PdfContent: RawByteString;
begin
  PdfStream := TMemoryStream.Create;
  try
    Pdf := TPdfDocument.Create;
    try
      // Create a new page and immediately save to confirm that
      // we can generate a valid empty (or near-empty) PDF.
      Pdf.AddPage;
      Pdf.SaveToStream(PdfStream);
    finally
      Pdf.Free;
    end;

    // Basic checks
    Check(PdfStream.Size > 0, 'PDF stream should not be empty');
    SetString(PdfContent, PAnsiChar(PdfStream.Memory), PdfStream.Size);
    Check(Copy(PdfContent, 1, 5) = '%PDF-', 'PDF header is missing or invalid');
    Check(Copy(PdfContent, Length(PdfContent) - 5, 6) = '%%EOF'#10,
      'PDF trailer is missing or invalid');
  finally
    PdfStream.Free;
  end;
end;

procedure TTestUiPdf.TextInsertion;
const
  EXPECTED_TEXT = 'Hello from mORMot PDF';

  // the PDF strings of each line, in a rectangle as wide as Fit plus Delta
  function Lines(const Text, Fit: RawUtf8; CharSpace, Delta: single): RawUtf8;
  var
    pdf: TPdfDocument;
    s: RawUtf8;
    i, j: PtrInt;
  begin
    result := '';
    pdf := TPdfDocument.Create(false, 1252);
    try
      pdf.AddPage;
      pdf.Canvas.SetFont('Arial', 10, []);
      pdf.Canvas.SetCharSpace(CharSpace);
      pdf.Canvas.MultilineTextRect(PdfRect(20, 700,
        20 + pdf.Canvas.TextWidth(Fit) + Delta, 600), Text, true);
      s := pdf.Canvas.Contents.Writer.ToPdfString;
    finally
      pdf.Free;
    end;
    i := PosEx('(', s);
    while i > 0 do
    begin
      j := PosEx(')', s, i);
      Append(result, copy(s, i, j - i + 1));
      i := PosEx('(', s, j);
    end;
  end;

  procedure Multiline(CharSpace: single);
  const
    CLIP: RawUtf8 = 'ABCDEFGH';
    WRAP: RawUtf8 = 'IJ KL MN OP QR ST UV';
  var
    i: PtrInt;
    first: RawUtf8;
  begin
    for i := 1 to length(CLIP) do
    begin
      first := copy(CLIP, 1, i);
      CheckEqual(Lines(CLIP, first, CharSpace, 0), Join(['(', first, ')']));
    end;
    CheckEqual(Lines(WRAP, WRAP, CharSpace, -1), '(IJ KL MN OP QR ST )(UV)');
    if CharSpace > 0 then
      for i := 4 to 6 do // the space after the last word is not visible
      begin
        first := copy(WRAP, 1, i * 3 - 1);
        CheckEqual(Lines(WRAP, first, CharSpace, 0),
          Join(['(', first, ')(', copy(WRAP, i * 3 + 1, 20), ')']));
      end;
  end;

  function ToAnsi(pdf: TPdfDocument; const Text: array of word): PdfString;
  begin
    pdf.Engine.UnicodeBufferToAnsiVar(@Text, length(Text),
      RawByteString(result));
  end;

  // Expected is the number of chars of each word
  procedure Words(CodePage: integer; const Text: array of word;
    const Expected: RawUtf8);
  var
    pdf: TPdfDocument;
    txt: PdfString;
    s: RawUtf8;
    i: integer;
  begin
    pdf := TPdfDocument.Create(false, CodePage);
    try
      txt := ToAnsi(pdf, Text);
      i := 1;
      while i <= length(txt) do
        Append(s, [length(pdf.Engine.AnsiToUnicodeString(
          pdf.Canvas.GetNextWord(txt, i))), ' ']);
      CheckEqual(s, Expected, 'GetNextWord');
    finally
      pdf.Free;
    end;
  end;

  // Expected is the number of chars of each line, in a rectangle of 5 kanjis
  procedure NoSpace(CharSpace: single; const Text: array of word;
    const Expected: RawUtf8);
  var
    pdf: TPdfDocument;
    txt: PdfString;
    s, lines: RawUtf8;
    i, j: PtrInt;
  begin
    pdf := TPdfDocument.Create(false, 932);
    try
      pdf.AddPage;
      pdf.Canvas.SetFont('MS Gothic', 10, []);
      pdf.Canvas.SetLeading(12);
      pdf.Canvas.SetCharSpace(CharSpace);
      txt := ToAnsi(pdf, Text);
      pdf.Canvas.MultilineTextRect(PdfRect(20, 700,
        20 + pdf.Canvas.TextWidth(copy(txt, 1, 5 * 2)), 600), txt, true);
      s := pdf.Canvas.Contents.Writer.ToPdfString;
    finally
      pdf.Free;
    end;
    i := PosEx('<', s);
    while i > 0 do
    begin
      j := PosEx('>', s, i);
      Append(lines, [(j - i) shr 2, ' ']);
      i := PosEx('<', s, j);
    end;
    CheckEqual(lines, Expected, 'MultilineTextRect');
  end;

const
  // the same wrapping of ideographs and punctuation in any of those code pages
  CODEPAGES: array[0..3] of integer = (932, 936, 949, 950);
var
  Pdf: TPdfDocumentGdi;
  PdfStream: TMemoryStream;
  PdfContent: RawByteString;
  i: PtrInt;
begin
  PdfStream := TMemoryStream.Create;
  try
    Pdf := TPdfDocumentGdi.Create;
    try
      Pdf.CompressionMethod := cmNone;
      Pdf.AddPage;
      // Set the font, size
      Pdf.VclCanvas.Font.Name := 'Arial';
      Pdf.VclCanvas.Font.Size := 12;
      // Draw some text
      Pdf.VclCanvas.TextOut(100, 100, EXPECTED_TEXT);
      // Save the PDF to a stream
      Pdf.SaveToStream(PdfStream);
    finally
      Pdf.Free;
    end;
    // Basic checks on the resulting stream
    Check(PdfStream.Size > 0, 'PDF stream should not be empty after adding text');
    SetString(PdfContent, PAnsiChar(PdfStream.Memory), PdfStream.Size);
    Check(PosEx(EXPECTED_TEXT, PdfContent) <> 0,
      'Expected text not found in the PDF content');
  finally
    PdfStream.Free;
  end;
  Multiline(0);
  Multiline(2.8);
  for i := 0 to high(CODEPAGES) do
    Words(CODEPAGES[i], [$4e2d, $6587, $ff08, $50, $44, $46, $ff09, $3002, $20,
      $6587, 13, 10, $41, $42, $20, $43], '1 1 7 3 3 1 ');
  Words(1251, [$416, $416, $20, $416, $416], '3 2 ');
  Words(1252, [$e9, $e9, $20, $e9, $e9], '3 2 ');
  for i := -1 to 1 do // a CRLF or a space at the end of a line is not visible
    NoSpace(i * 2.8, [$65e5, $672c, $65e5, $672c, $65e5, $672c, $65e5, $672c,
      $65e5, $672c, 13, 10, $65e5, $672c, $65e5, $672c, $65e5, $20, $65e5],
      '5 5 5 1 ');
  NoSpace(0, [$65e5, $672c, $65e5, $672c, $65e5, $3002, $65e5, $672c, $65e5],
    '4 5 ');
end;

const
  EMF: RawByteString = // some compressed EMF file content
  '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' +
  'TcOTWYpNw5NZik3Dk1mKTcOTWYpNw5NZig0sady5L92TWYpNw5NZik3Dk1mKTcOTWYpNw5NZik3Dk1mK' +
  'TcOTWYpNw5NZik3Dk1mKTcOTWYpNw5NZLDbWy3syS7GBJY0796V7MkuxaXgyi8XGenlPZik2DU9msdhY' +
  'L+/JLBYb6+U9maXYNDyZxWJjvbwnsxSbhiezFJuGJ7NYbKyX92SWYtPwZJZiA0saG+tL92QWi4318p7M' +
  'UmwansxSbBqezGKxsV7ek1mKTcOTWSw21st7MovFxnp5T2YpNg1PZrHYWC/vySzFpuHJLMWm4cksFhvr' +
  '5T2Zpdg0PJml2DQ8mcViY728J7MUm4YnsxSbhiezWGysl/dklmLT8GQWi41NWNLYWENsGp7MUmwansxi' +
  'sbFe3pNZLDbWy3syS7FpeDKLxcZ6eU9mKTYNT2YpNg1PZrHYWMYm4cksxabhySzFpuHJLBYb6+U9maXY' +
  'NDyZpdg0PJnFYmO9vCezFJuGJ7NYbGzCksbGGmLT8GSWYtPwZBaLjU1YwCbhySzFpuHJLMWm4cksFhvr' +
  '5T2Zpdg0PJml2DQ8mcViY728J7MUm4YnsxSbhiezWGysgiezFJuGJ7NYbKyCJ7NYbKyCJ7MUm4Yns1hs' +
  'rIIns1hsrIInsxSbhiezWGysgiezFJuGJ7MUm4Yns1hsrIInsxSbhiezFJuGJ7NYbKyCJ7MUm4YnsxSb' +
  'hiezWGysgiezFJuGJ7NYbKyCJ7NYbKyCJ7MUm4Yns1hsrIInsxSbhiezFJuGJ7NYbKyCJ7MUm4YnsxSb' +
  'hiezWGysgiezFJuGJ7MUm4Yns1hsrIInsxSbhiezWGysgiezWGysgiezFJuGJ7NYbKyCJ7NYbKyCJ7MU' +
  'W7GezMWwYjowNF/uYhwkLfNBa2urywyrfFtT6t0MN9vNc3PD+NCG6Y1TrprWiAIr0vlD3I6Fw9woP8Q1' +
  'jz/dDXej3ZClzk14r9LVXTW1kca7FgzLrfNaWG5KyG/40tuNtM7LvavpM665+Q+G+dsXdVoc3x5vK5fK' +
  'WP0ebanRbmgol+oYnDQrW+6mTLl3Hln9FZS7n5W7K+Gi8ZIw3vqLIZ2yZd44wufWeWzS1Ebaxn17Dfzy' +
  'CW6jv67RdXcuf1/o69I+T+fTdim0j3Ry8TccmqZuqswsX2i+d/n7Qnv9f1RSHw29k+n/Bw==';

// this function is not available in PUREMORMOT2 mode
function UncompressString(const data: RawByteString): RawByteString;
begin
  SetLength(result, PCardinal(data)^);
  SetLength(result, UncompressMem(@PByteArray(data)[12], pointer(result),
    length(data) - 12, length(result)));
end;

procedure TTestUiPdf.MetafileRenderingAndOrientation;
var S: RawByteString;
    MS: TMemoryStream;
    MF: TMetaFile;
    Doc: TPdfDocument;
    Page: TPdfPage;
    orientation: boolean;
    hashes: array[boolean] of cardinal;
    i,j: integer;
begin
  S := UncompressString(Base64ToBin(EMF));
  CheckHash(S, $5BB4C8B1);
  MS := TMemoryStream.Create;
  try
    with TPdfDocument.Create do
    try
      Info.CreationDate := FIXED_DATE; // force fixed date and creator for Hash32()
      Info.Data.PdfTextByName('Producer').Value := 'Synopse PDF engine';
      ScreenLogPixels := 96; // the hash of a 96 DPI screen, any screen
      AddPage;
      MF := TMetaFile.Create;
      try
        MS.Write(pointer(S)^, length(S));
        MS.Position := 0;
        MF.LoadFromStream(MS);
        RenderMetaFile(Canvas, MF);
        Check(Canvas.Page.Font.Name = 'Tahoma');
      finally
        MF.Free;
      end;
      MS.Clear;
      SaveToStream(MS, FIXED_DATE);
      // force constant Arial,Bold and Tahoma FontBBox
      SetString(S, PAnsiChar(MS.Memory), MS.Position);
      if (Unicode_CodePage <> 1252) {$ifdef CPU64} or true{$endif} then
        Check(length(S) > 6300)
      else
      begin
        i := PosEx('/FontBBox[', S);
        if CheckFailed(i <> 0) then
          exit;
        FillCharFast(S[i], 32, 32);
        j := PosEx('/FontBBox[', S);
        if CheckFailed(j <> 0) then
          exit;
        FillCharFast(S[j], 32, 32);
        i := PosEx('/FontBBox[', S);
        if CheckFailed(i <> 0) then
          exit;
        FillCharFast(S[i], 32, 32);
        // no lone S after a line
        CheckHash(S, {$ifdef LIBDEFLATESTATIC} $6CD2F02C {$else} $439DB6C2 {$endif});
      end;
    finally
      Free;
    end;
    MF := TMetafile.Create;
    try
      // create test metafile
      MF.Width := 700;
      MF.Height := 700;
      with TMetafileCanvas.Create(MF, 0) do
      try
        MoveTo(0, 0);
        LineTo(700, 700);
        MoveTo(0, 700);
        LineTo(700, 0);
      finally
        Free;
      end;
      // create page in portrait/landscape orientation, and render metafile to it
      for orientation := false to true do
      begin
        Doc := TPdfDocument.Create;
        try
          Doc.GeneratePDF15File := True;
          Doc.Info.CreationDate := FIXED_DATE; // force fixed date for Hash32()
          Doc.Info.Data.PdfTextByName('Producer').Value := 'Synopse PDF engine';
          Doc.CompressionMethod := cmNone;
          Doc.DefaultPaperSize := psA4;
          Page := Doc.AddPage;
          Page.PageLandscape := orientation;
          Check(Page.PageLandscape = orientation);
          if orientation then
          begin
            CheckEqual(842, Page.PageWidth);
            CheckEqual(595, Page.PageHeight);
          end
          else
          begin
            CheckEqual(595, Page.PageWidth);
            CheckEqual(842, Page.PageHeight);
          end;
          MS.Clear;
          RenderMetaFile(Doc.Canvas, MF);
          Doc.SaveToStream(MS, FIXED_DATE);
          Check(MS.Size > 0);
          SetString(S, PAnsiChar(MS.Memory), MS.Position);
          Check(CountOccurrences(' l'#10, S) >= 2,
            'Metafile lines were not rendered into the PDF content');
          Check(CountOccurrences('S'#10, S) >= 2,
            'Metafile strokes were not rendered into the PDF content');
          hashes[orientation] := Hash32(MS.Memory, integer(MS.Position));
        finally
          Doc.Free;
        end;
      end;
      CheckNotEqual(hashes[false], hashes[true]);
    finally
      MF.Free;
    end;
  finally
    MS.Free;
  end;
end;

procedure TTestUiPdf.MultiplePages;
var
  Pdf: TPdfDocumentGdi;
  PdfStream: TMemoryStream;
  PdfContent: RawByteString;
  PageCount: integer;
begin
  PdfStream := TMemoryStream.Create;
  try
    Pdf := TPdfDocumentGdi.Create;
    try
      Pdf.GeneratePDF15File := false;
      // Add multiple pages
      Pdf.AddPage;
      Pdf.VclCanvas.TextOut(50, 50, 'Page 1');
      Pdf.AddPage;
      Pdf.VclCanvas.TextOut(50, 50, 'Page 2');
      Pdf.AddPage;
      Pdf.VclCanvas.TextOut(50, 50, 'Page 3');
      Pdf.SaveToStream(PdfStream);
    finally
      Pdf.Free;
    end;
    // Quick checks
    Check(PdfStream.Size > 0, 'PDF stream should not be empty after multiple pages');
    SetString(PdfContent, PAnsiChar(PdfStream.Memory), PdfStream.Size);
    PageCount := CountOccurrences('/Type/Page/Parent', PdfContent);
    CheckEqual(PageCount, 3, 'The number of pages in the PDF is incorrect');
  finally
    PdfStream.Free;
  end;
end;

procedure TTestUiPdf.PDFMetadata;
var
  Pdf: TPdfDocumentGDI;
  PdfStream: TMemoryStream;
  PdfContent: RawByteString;
begin
  PdfStream := TMemoryStream.Create;
  try
    Pdf := TPdfDocumentGDI.Create;
    try
      Pdf.GeneratePDF15File := false;
      Pdf.Info.Author := 'mORMot Test Framework';
      Pdf.Info.Title := 'PDF (Metadata) \ Test';
      Pdf.Info.Subject := 'Testing PDF Metadata Fields';
      Pdf.Info.Creator := 'mORMot2 tests';
      Pdf.Info.Keywords := 'pdf, mORMot';
      Check(Pdf.Info.Title = 'PDF (Metadata) \ Test');
      Pdf.AddPage;
      Pdf.SaveToStream(PdfStream);
    finally
      Pdf.Free;
    end;
    Check(PdfStream.Size > 0, 'PDF stream should not be empty after adding metadata');
    SetString(PdfContent, PAnsiChar(PdfStream.Memory), PdfStream.Size);
    Check(PosEx('/Author(mORMot Test Framework)', PdfContent) <> 0,
      'PDF metadata author field is incorrect or missing');
    Check(PosEx('/Title(PDF \(Metadata\) \\ Test)', PdfContent) <> 0,
      'PDF metadata title field is incorrect or missing');
    Check(PosEx('/Subject(Testing PDF Metadata Fields)', PdfContent) <> 0,
      'PDF metadata subject field is incorrect or missing');
    Check(PosEx('/Creator(mORMot2 tests)', PdfContent) <> 0,
      'PDF metadata creator field is incorrect or missing');
    Check(PosEx('/Keywords(pdf, mORMot)', PdfContent) <> 0,
      'PDF metadata keywords field is incorrect or missing');
  finally
    PdfStream.Free;
  end;
end;

function SavedPdf(Doc: TPdfDocument): RawByteString;
var
  ms: TMemoryStream;
begin
  ms := TMemoryStream.Create;
  try
    Doc.SaveToStream(ms, FIXED_DATE);
    SetString(result, PAnsiChar(ms.Memory), ms.Size);
  finally
    ms.Free;
  end;
end;

function Nibble(c: AnsiChar): integer;
begin
  case c of
    '0'..'9':
      result := ord(c) - ord('0');
    'A'..'F':
      result := ord(c) - (ord('A') - 10);
    'a'..'f':
      result := ord(c) - (ord('a') - 10);
  else
    result := 0;
  end;
end;

// the bytes of the (literal) or <hex> string written after Key
function PdfStringAfter(const s, Key: RawByteString): RawByteString;
var
  p: integer;
begin
  result := '';
  p := PosEx(Key, s);
  if p = 0 then
    exit;
  inc(p, length(Key));
  while (p <= length(s)) and
        (s[p] = ' ') do
    inc(p);
  if p > length(s) then
    exit;
  if s[p] = '<' then
  begin
    inc(p);
    while (p < length(s)) and
          (s[p] <> '>') do
    begin
      result := result + AnsiChar(Nibble(s[p]) shl 4 + Nibble(s[p + 1]));
      inc(p, 2);
    end;
  end
  else if s[p] = '(' then
  begin
    inc(p);
    while (p <= length(s)) and
          (s[p] <> ')') do
    begin
      if s[p] = '\' then
      begin
        inc(p);
        case s[p] of
          'n':
            result := result + #10;
          'r':
            result := result + #13;
          't':
            result := result + #9;
          'b':
            result := result + #8;
          'f':
            result := result + #12;
          '0'..'7':
            begin
              result := result + AnsiChar((ord(s[p]) - 48) * 64 +
                (ord(s[p + 1]) - 48) * 8 + (ord(s[p + 2]) - 48));
              inc(p, 2);
            end;
        else
          result := result + s[p];
        end;
      end
      else
        result := result + s[p];
      inc(p);
    end;
  end;
end;

procedure TTestUiPdf.UnicodeWidth;

  procedure FallBackFont;
  const
    // two characters of Arial, then a math symbol it does not have
    TXT: array[0..3] of WideChar = (
      WideChar($0414), WideChar($0430), WideChar($2200), #0);
  var
    pdf: TPdfDocument;
    s, font: RawUtf8;
    i: PtrInt;
  begin
    pdf := TPdfDocument.Create(false, 1252);
    try
      pdf.AddPage;
      font := pdf.Canvas.SetFont('Arial', 10, []).ShortCut;
      pdf.Canvas.TextOutW(20, 700, @TXT);
      pdf.Canvas.TextOut(20, 650, 'next');
      s := pdf.Canvas.Contents.Writer.ToPdfString;
    finally
      pdf.Free;
    end;
    i := PosEx(' Tf'#10, s, PosEx('> Tj', s));
    Check((i > 0) and (s[i + 4] = '<'), 'string in the fallback font');
    i := PosEx('(next)', s);
    while (i > 0) and
          (s[i] <> '/') do
      dec(i);
    Check((i > 0) and (copy(s, i + 1, length(font) + 1) = font + ' '),
      'the next text is in Arial');
  end;

var
  pdf: TPdfDocument;
  w: array[0..1] of WideChar;
begin
  // FPC read fUsedWide[] before FindOrAddUsedWideChar reallocated it
  pdf := TPdfDocument.Create;
  try
    pdf.AddPage;
    pdf.Canvas.SetFont('Arial', 10, []);
    w[1] := #0;
    w[0] := WideChar($0418); // not WinAnsi: drawn before it was ever measured
    pdf.Canvas.TextOutW(20, 700, @w);
    w[0] := WideChar($0416);
    Check(pdf.Canvas.UnicodeTextWidth(@w) > 0, 'measured');
    Check(SavedPdf(pdf) <> '', 'saved');
  finally
    pdf.Free;
  end;
  FallBackFont;
end;

procedure TTestUiPdf.EscapeBackspace;
var
  pdf: TPdfDocument;
  s: RawByteString;
begin
  pdf := TPdfDocument.Create;
  try
    pdf.GeneratePDF15File := false;
    pdf.CompressionMethod := cmNone;
    pdf.Info.Subject := 'a'#8'b';
    pdf.AddPage;
    s := SavedPdf(pdf);
  finally
    pdf.Free;
  end;
  // ISO 32000-1 7.3.4.2 defines \b - a reader takes \B as a plain B
  Check(PosEx('/Subject(a\bb)', s) > 0, 'backspace escaped as \b');
end;

procedure TTestUiPdf.EncryptedUnicodeString;
{$ifndef NO_USE_PDFSECURITY}
const
  KNOWN = 'ABCDEFGHIJKLMNOPQRSTUVWX';
var
  pdf: TPdfDocument;
  w: array[0..1] of WideChar;
  s, sub, tit: RawByteString;
  i: integer;
begin
  w[0] := WideChar($0416); // two Cyrillic letters: a <FEFF..> text string
  w[1] := WideChar($0417);
  pdf := TPdfDocument.Create(false, 0, pdfaNone,
    TPdfEncryption.New(elRC4_40, '', 'owner', PDF_PERMISSION_ALL));
  try
    pdf.GeneratePDF15File := false;
    pdf.CompressionMethod := cmNone;
    pdf.Info.Subject := KNOWN;
    pdf.Info.Data.AddItem('Title', TPdfTextUtf8.Create(RawUnicodeToUtf8(@w, 2)));
    pdf.AddPage;
    s := SavedPdf(pdf);
  finally
    pdf.Free;
  end;
  // RC4 restarts for each string of an object: the known Subject gives the
  // key stream, which decrypts the Title of the same Info dictionary
  sub := PdfStringAfter(s, '/Subject');
  tit := PdfStringAfter(s, '/Title');
  if not CheckEqual(length(sub), length(KNOWN), 'subject') or
     not CheckEqual(length(tit), 6, 'title: BOM and two characters') then
    exit;
  for i := 1 to length(tit) do
    tit[i] := AnsiChar(ord(tit[i]) xor ord(sub[i]) xor ord(KNOWN[i]));
  Check(tit = mormot.core.text.HexToBin('FEFF04160417'), 'BOM and UTF-16BE encrypted together');
end;
{$else}
begin
end;
{$endif NO_USE_PDFSECURITY}

procedure TTestUiPdf.WinAnsiToUnicodeBlocks;

  procedure SymbolFont(CodePage: integer; const Name: RawUtf8;
    Symbol, AsText: word); // two code points of the same glyph
  var
    pdf: TPdfDocument;
    w: array[0..1] of WideChar;
    s, glyph: RawUtf8;
    i, j: PtrInt;
  begin
    pdf := TPdfDocument.Create(false, CodePage);
    try
      pdf.AddPage;
      if pdf.Canvas.SetFont(Name, 10, [], SYMBOL_CHARSET).Name <> Name then
      begin
        CheckUtf8(true, 'no %', [Name]);
        exit;
      end;
      w[1] := #0;
      w[0] := WideChar(Symbol);
      pdf.Canvas.TextOutW(20, 700, @w);
      w[0] := WideChar(AsText);
      pdf.Canvas.TextOutW(40, 700, @w);
      s := pdf.Canvas.Contents.Writer.ToPdfString;
    finally
      pdf.Free;
    end;
    i := PosEx('> Tj', s);
    j := PosEx('> Tj', s, i + 1);
    glyph := copy(s, i - 4, 4);
    CheckUtf8((i > 4) and (j > 0) and (glyph <> '0000') and
      (copy(s, j - 4, 4) = glyph), '% in %', [Name, CodePage]);
  end;

var
  pdf: TPdfDocument;
  txt: PdfString;
  s: RawByteString;
  c, p, q, n, blocks: integer;
begin
  txt := '';
  for c := 33 to 255 do
    if (c < 127) or
       (c > 160) then
      txt := txt + AnsiChar(c);
  pdf := TPdfDocument.Create(false, 0, pdfa1B);
  try
    pdf.CompressionMethod := cmNone;
    pdf.AddPage;
    pdf.Canvas.SetFont('Arial', 10, []);
    pdf.Canvas.TextOut(20, 700, txt);
    s := SavedPdf(pdf);
  finally
    pdf.Free;
  end;
  // at most 100 entries per bfchar block (Adobe CMap specification, 7.4)
  blocks := 0;
  p := PosEx(' beginbfchar', s);
  while p > 0 do
  begin
    q := p;
    while (q > 1) and
          (s[q - 1] in ['0'..'9']) do
      dec(q);
    n := GetInteger(@s[q]);
    CheckUtf8(n <= 100, 'beginbfchar %', [n]);
    inc(blocks);
    p := PosEx(' beginbfchar', s, p + 1);
  end;
  Check(blocks > 1, 'the WinAnsi /ToUnicode needs several blocks');
  // not the first byte of a MBCS character
  SymbolFont(936, 'Wingdings', $f0fc, $fc);
  SymbolFont(950, 'Wingdings', $f0fc, $fc);
  SymbolFont(932, 'Symbol', $f0b7, $ff77);
  SymbolFont(1251, 'Wingdings', $f088, $20ac); // as in this code page
end;

procedure TTestUiPdf.OutlineBeforePage;
var
  pdf: TPdfDocument;
  s: RawByteString;
  p, q: integer;
  raised: boolean;
begin
  pdf := TPdfDocument.Create(true);
  try
    pdf.GeneratePDF15File := false;
    pdf.CompressionMethod := cmNone;
    raised := false;
    try
      pdf.CreateOutline('no page yet', 0, 100);
    except
      on EPdfInvalidOperation do
        raised := true;
    end;
    Check(raised, 'an outline with a position needs a page');
    Check(pdf.OutlineRoot.First = nil, 'no entry left');
    pdf.AddPage;
    pdf.CreateOutline('on a page', 0, 100);
    Check(pdf.OutlineRoot.First <> nil);
    s := SavedPdf(pdf);
    // the root counts the one entry, not the failed one too
    p := PosEx('/Type/Outlines', s);
    q := PosEx('>>', s, p);
    if Check((p > 0) and (q > p), 'Outlines dictionary') then
      Check(PosEx('/Count 1', copy(s, p, q - p)) > 0, 'one entry counted');
  finally
    raised := false;
    try
      pdf.Free; // the failed entry must not be freed a second time
    except
      raised := true;
    end;
    Check(not raised, 'document freed');
  end;
end;

type
  TPdfDocumentAccess = class(TPdfDocument); // GetTrueTypeFontIndex

procedure TTestUiPdf.AddFontKeepsIndexes;
var
  pdf: TPdfDocumentAccess;
  verdana: TPdfFont;
  i: integer;
begin
  pdf := TPdfDocumentAccess.Create;
  try
    pdf.FontFallBackName := 'Tahoma';
    i := pdf.GetTrueTypeFontIndex('Verdana');
    if not Check(i >= 0, 'Verdana installed') then
      exit;
    pdf.AddPage;
    verdana := pdf.Canvas.SetFont('Verdana', 10, []); // created before the insert
    pdf.Canvas.SetFont('No Such mORMot Font', 10, []); // resolved and cached
    // sorts first: every index after it moves
    Check(pdf.AddTrueTypeFont('AAA mORMot Test Font'));
    Check(pdf.FontFallBackName = 'Tahoma', 'fallback kept');
    CheckEqual(pdf.GetTrueTypeFontIndex('Verdana'), i + 1, 'name cache');
    Check(pdf.Canvas.SetFont('Verdana', 10, []) = verdana, 'created font reused');
    // a style not created yet: made from the cached index of the raster font
    Check(pdf.Canvas.SetFont('No Such mORMot Font', 10, [pfsBold]) =
          pdf.Canvas.SetFont('Tahoma', 10, [pfsBold]), 'raster font');
  finally
    pdf.Free;
  end;
end;

procedure TTestUiPdf.NewDocDropsPage;
var
  pdf: TPdfDocument;
  page: TPdfPage;
  raised: boolean;
  s: RawByteString;
begin
  pdf := TPdfDocument.Create;
  try
    pdf.AddPage;
    Check(pdf.Canvas.Page <> nil);
    pdf.NewDoc; // frees the page and its content stream
    raised := false;
    try
      page := pdf.Canvas.Page; // raises without a page
      Check(page = nil);
    except
      on EPdfInvalidOperation do
        raised := true;
    end;
    Check(raised, 'no reference to the freed page');
  finally
    pdf.Free;
  end;
  {$ifndef NO_USE_PDFSECURITY}
  // the /Encrypt dictionary was freed with the trailer of the first document
  pdf := TPdfDocument.Create(false, 0, pdfaNone,
    TPdfEncryption.New(elRC4_40, '', 'owner', PDF_PERMISSION_ALL));
  try
    pdf.AddPage;
    pdf.NewDoc;
    pdf.AddPage;
    raised := false;
    try
      s := SavedPdf(pdf);
    except
      raised := true;
    end;
    Check(not raised and (PosEx('/Encrypt', s) > 0), 'encrypted after NewDoc');
  finally
    pdf.Free;
  end;
  {$endif NO_USE_PDFSECURITY}
end;

procedure TTestUiPdf.RasterFontCache;
const
  UNKNOWN = 'No Such mORMot Font';
  // a circle Arial and Tahoma have, then a character of both GBK and Big5
  TXT: array[0..2] of WideChar = (WideChar($25cf), WideChar($4e2d), #0);

  procedure ChineseFallBack;
  const
    NAMES: array[0..3] of RawUtf8 = ('Arial', 'Tahoma', 'Wingdings', UNKNOWN);
    SIMSUN: array[0..1] of WideChar = (WideChar($5b8b), WideChar($4f53));
  var
    pdf: TPdfDocumentAccess;
    s: RawByteString;
    i: PtrInt;
  begin
    pdf := TPdfDocumentAccess.Create(false, 936);
    try
      if (pdf.GetTrueTypeFontIndex('SimSun') < 0) and
         (pdf.GetTrueTypeFontIndex(RawUnicodeToUtf8(@SIMSUN, 2)) < 0) then
      begin
        Check(true, 'no SimSun');
        exit;
      end;
      pdf.GeneratePdf15File := false;
      pdf.CompressionMethod := cmNone;
      pdf.AddPage;
      for i := 0 to high(NAMES) do
      begin
        pdf.Canvas.SetFont(NAMES[i], 1000, []);
        CheckEqual(round(pdf.Canvas.UnicodeTextWidth(@TXT[1])), 1000, NAMES[i]);
        pdf.Canvas.TextOutW(20, 700, @TXT);
      end;
      s := SavedPdf(pdf);
    finally
      pdf.Free;
    end;
    // Arial shows the circle only, then another string is in the fallback font
    i := PosEx(' Tf'#10, s, PosEx('> Tj', s));
    Check((i > 0) and (s[i + 4] = '<'), 'string after Arial');
    Check(PosEx('0000> Tj', s) = 0, 'missing glyph');
  end;

  procedure Big5;
  var
    pdf: TPdfDocument;
    s: RawByteString;
  begin
    pdf := TPdfDocument.Create(false, 950);
    try
      CheckEqual(pdf.CharSet, CHINESEBIG5_CHARSET, 'Big5');
      pdf.GeneratePdf15File := false;
      pdf.CompressionMethod := cmNone;
      pdf.AddPage;
      pdf.Canvas.SetFont('Arial', 10, []);
      pdf.Engine.UnicodeBufferToAnsiVar(@TXT[1], 1, s);
      pdf.Canvas.TextOut(20, 700, s);
      s := SavedPdf(pdf);
    finally
      pdf.Free;
    end;
    Check(PosEx('> Tj', s) > 0, 'PdfString is Big5, not WinAnsi');
  end;

var
  pdf: TPdfDocument;
  form: TPdfFormWithCanvas;
begin
  pdf := TPdfDocument.Create;
  try
    pdf.FontFallBackName := 'Tahoma';
    form := TPdfFormWithCanvas.Create(pdf, 200, 100);
    pdf.AddXObject('FormR', form); // owned by the document from here
    form.Canvas.SetFont(UNKNOWN, 10, []); // resolved and cached
    // sorts first: every index after it moves
    Check(pdf.AddTrueTypeFont('AAA mORMot Test Font'));
    Check(form.Canvas.SetFont(UNKNOWN, 10, [pfsItalic]) =
          form.Canvas.SetFont('Tahoma', 10, [pfsItalic]), 'form canvas');
    form.CloseCanvas;
    pdf.AddPage;
    pdf.Canvas.SetFont(UNKNOWN, 10, []); // resolved and cached
    pdf.FontFallBackName := 'Verdana';
    Check(pdf.Canvas.SetFont(UNKNOWN, 10, []) =
          pdf.Canvas.SetFont('Verdana', 10, []), 'new fallback');
    Check(pdf.Canvas.SetFont(UNKNOWN, 10, [], -1, -1, true) =
          pdf.Canvas.SetFont('Courier New', 10, []), 'fixed width');
  finally
    pdf.Free;
  end;
  ChineseFallBack; // the default fallback should have Chinese characters
  Big5;
end;

procedure TTestUiPdf.NewDocRenewsKey;
{$ifndef NO_USE_PDFSECURITY}
var
  pdf: TPdfDocument;
  first, second: RawByteString;
begin
  pdf := TPdfDocument.Create(false, 0, pdfaNone,
    TPdfEncryption.New(elRC4_128, '', 'owner', PDF_PERMISSION_ALL));
  try
    pdf.CompressionMethod := cmNone;
    pdf.Info.Subject := 'AAAAAAAA';
    pdf.AddPage;
    first := PdfStringAfter(SavedPdf(pdf), '/Subject');
    pdf.NewDoc; // a new file ID, so a new key
    pdf.Info.Subject := 'AAAAAAAA';
    pdf.AddPage;
    second := PdfStringAfter(SavedPdf(pdf), '/Subject');
  finally
    pdf.Free;
  end;
  // with empty pages, the Info dictionary is the last object encrypted by one
  // save and the first by the next: the RC4 key cached for it was the old one
  CheckEqual(length(second), 8, 'subject');
  Check(second <> first, 'encrypted with the key of the new document');
end;
{$else}
begin
end;
{$endif NO_USE_PDFSECURITY}

procedure TTestUiPdf.NewDocEndsDirectSave;
var
  pdf: TPdfDocument;
  left: TMemoryStream;
  s: RawByteString;
begin
  left := TMemoryStream.Create;
  try
    pdf := TPdfDocument.Create;
    try
      pdf.AddPage;
      pdf.SaveToStreamDirectBegin(left); // never ended
      pdf.NewDoc;
      pdf.AddPage;
      s := SavedPdf(pdf); // raised "SaveToStreamDirectBegin called twice"
    finally
      pdf.Free;
    end;
  finally
    left.Free;
  end;
  Check(PosEx('%%EOF', s) > 0, 'saved after NewDoc');
end;

procedure TTestUiPdf.CatalogGetters;
var
  pdf: TPdfDocument;
begin
  pdf := TPdfDocument.Create;
  try
    Check(pdf.Info.HasData, 'HasData');
    pdf.Root.NonFullScreenPageMode := pmUseOutlines;
    Check(pdf.Root.NonFullScreenPageMode = pmUseOutlines,
      'NonFullScreenPageMode reads ViewerPreferences');
  finally
    pdf.Free;
  end;
end;

const
  // 8 x 8 pixels, one component (grayscale) and four (CMYK)
  JPEG_GRAY = '/9j/4AAQSkZJRgABAQAAAQABAAD/2wBDABALDA4MChAODQ4SERATGCgaGBYWGDEj' +
    'JR0oOjM9PDkzODdASFxOQERXRTc4UG1RV19iZ2hnPk1xeXBkeFxlZ2P/wAALCAAIAAgBAREA' +
    '/8QAFAABAAAAAAAAAAAAAAAAAAAAAP/EABQQAQAAAAAAAAAAAAAAAAAAAAD/2gAIAQEAAD8A' +
    'P//Z';
  JPEG_CMYK = '/9j/7gAOQWRvYmUAZAAAAAAA/9sAQwAQCwwODAoQDg0OEhEQExgoGhgWFhgxIyUd' +
    'KDozPTw5Mzg3QEhcTkBEV0U3OFBtUVdfYmdoZz5NcXlwZHhcZWdj/8AAFAgACAAIBEMRAE0R' +
    'AFkRAEsRAP/EABUAAQEAAAAAAAAAAAAAAAAAAAcB/8QAFBABAAAAAAAAAAAAAAAAAAAAAP/a' +
    'AA4EQwBNAFkASwAAPwBAQfkB/9k=';

procedure TTestUiPdf.JpegColorSpace;
var
  pdf: TPdfDocument;
  jpg: TJpegImage;
  ms: TMemoryStream;
  img: TPdfImage;
  raised: boolean;
  nojpeg: RawByteString;

  procedure Load(const b64: RawUtf8);
  var
    bin: RawByteString;
  begin
    bin := Base64ToBin(b64);
    ms.Clear;
    ms.WriteBuffer(pointer(bin)^, length(bin));
    ms.Position := 0;
  end;

begin
  pdf := TPdfDocument.Create;
  ms := TMemoryStream.Create;
  try
    pdf.AddPage;
    // a grayscale TJpegImage is not RGB
    Load(JPEG_GRAY);
    jpg := TJpegImage.Create;
    try
      jpg.LoadFromStream(ms);
      img := TPdfImage.Create(pdf, jpg, true);
      try
        CheckEqual(img.Attributes.PdfNameByName('ColorSpace').Value,
          'DeviceGray', 'TJpegImage');
      finally
        img.Free;
      end;
    finally
      jpg.Free;
    end;
    // what cannot be written raises, nothing incomplete is left
    Load(JPEG_CMYK);
    jpg := TJpegImage.Create;
    try
      jpg.LoadFromStream(ms);
      raised := false;
      try
        TPdfImage.Create(pdf, jpg, true).Free;
      except
        on EPdfInvalidValue do
          raised := true;
      end;
      Check(raised, 'CMYK TJpegImage');
    finally
      jpg.Free;
    end;
    Load(JPEG_CMYK);
    raised := false;
    try
      TPdfImage.CreateJpegDirect(pdf, ms, true).Free;
    except
      on EPdfInvalidValue do
        raised := true;
    end;
    Check(raised, 'CMYK JPEG');
    nojpeg := 'some text, not a JPEG';
    ms.Clear;
    ms.WriteBuffer(pointer(nojpeg)^, length(nojpeg));
    raised := false;
    try
      TPdfImage.CreateJpegDirect(pdf, ms, true).Free;
    except
      on EPdfInvalidValue do
        raised := true;
    end;
    Check(raised, 'not a JPEG');
  finally
    ms.Free;
    pdf.Free;
  end;
end;

procedure TTestUiPdf.ZeroAdvanceMeasured;

  procedure SameWidth(CodePage: integer; Standard: boolean;
    const Chars: array of word; Expected: integer);
  var
    pdf: TPdfDocument;
    u: SynUnicode;
    s: PdfString;
    w: single;
    i: integer;
  begin
    SetString(u, PWideChar(@Chars[0]), length(Chars));
    pdf := TPdfDocument.Create(false, CodePage);
    try
      pdf.StandardFontsReplace := Standard;
      pdf.Engine.UnicodeBufferToAnsiVar(pointer(u), length(u), s);
      pdf.AddPage;
      pdf.Canvas.SetFont('Arial', 1000, [], DEFAULT_CHARSET);
      for i := 1 to 2 do
      begin
        w := pdf.Canvas.UnicodeTextWidth(pointer(u));
        if Expected <> 0 then
          CheckEqual(round(w), Expected);
        CheckSame(pdf.Canvas.TextWidth(s), w, 1E-3, 'as displayed');
        CheckEqual(pdf.Canvas.MeasureText(s, w + 0.1), length(s) + 1);
        CheckEqual(pdf.Canvas.MeasureText(s, w - 0.1),
          length(s) - ord(CodePage = 936), 'index of the last character');
        pdf.Canvas.TextOut(20, 700, s); // now with the associated Unicode font
      end;
    finally
      pdf.Free;
    end;
  end;

var
  pdf: TPdfDocument;
  w: array[0..2] of WideChar;
  w1, w2: single;
begin
  pdf := TPdfDocument.Create;
  try
    pdf.AddPage;
    pdf.Canvas.SetFont('Arial', 10, []);
    w[0] := 'a';
    w[1] := #0;
    w1 := pdf.Canvas.UnicodeTextWidth(@w);
    w[1] := WideChar($0301); // combining acute accent: advances by 0
    w[2] := #0;
    w2 := pdf.Canvas.UnicodeTextWidth(@w);
    CheckSame(w1, w2, 1E-6, 'a combining mark adds no width');
    w[0] := WideChar($2200); // a math symbol Arial does not have
    w[1] := #0;
    w1 := pdf.Canvas.UnicodeTextWidth(@w);
    pdf.UseFontFallBack := false;
    CheckSame(pdf.Canvas.UnicodeTextWidth(@w), 6, 1E-6, 'default width');
    pdf.Canvas.SetFont(StringToUtf8(pdf.FontFallBackName), 10, []);
    w2 := pdf.Canvas.UnicodeTextWidth(@w);
    CheckSame(w1, w2, 1E-6, 'width in the fallback font');
  finally
    pdf.Free;
  end;
  // whatever the system code page is
  SameWidth(1252, true, [$e9, ord('t'), $e9], 1390);
  SameWidth(1252, false, [$e9, ord('t'), $e9], 1390);
  SameWidth(1251, false, [ord('i'), $0416, $0438], 1704);
  SameWidth(936, false, [ord('i'), $4e2d, $6587], 0);
end;

procedure TTestUiPdf.ReducedFontChecksum;
{$ifndef NO_USE_UNISCRIBE}
var
  pdf: TPdfDocument;
  s: RawByteString;
  p, len, i: integer;
  sum: cardinal;
begin
  pdf := TPdfDocument.Create;
  try
    pdf.GeneratePDF15File := false;
    pdf.CompressionMethod := cmNone;
    pdf.EmbeddedTtf := true;
    pdf.AddPage;
    pdf.Canvas.SetFont('Arial', 10, []);
    pdf.Canvas.TextOut(20, 700, 'Hello');
    s := SavedPdf(pdf);
  finally
    pdf.Free;
  end;
  // the subset of a hinted face keeps 10 tables, so ReduceTTF rebuilds it
  p := PosEx('/Length1 ', s);
  if not Check(p > 0, 'FontFile2') then
    exit;
  len := GetInteger(@s[p + 9]);
  p := PosEx('stream', s, p);
  if not Check(p > 0, 'stream') then
    exit;
  inc(p, 6);
  if s[p] = #13 then
    inc(p);
  inc(p); // #10
  if not Check(p + len - 1 <= length(s), 'font data') then
    exit;
  // the whole font sums to $B1B0AFBA, its tables read as big-endian words
  sum := 0;
  i := 0;
  while i < len do
  begin
    sum := sum + cardinal(ord(s[p + i])) shl 24;
    if i + 1 < len then
      sum := sum + cardinal(ord(s[p + i + 1])) shl 16;
    if i + 2 < len then
      sum := sum + cardinal(ord(s[p + i + 2])) shl 8;
    if i + 3 < len then
      sum := sum + cardinal(ord(s[p + i + 3]));
    inc(i, 4);
  end;
  CheckEqual(sum, $B1B0AFBA, 'head.checkSumAdjustment');
end;
{$else}
begin
end;
{$endif NO_USE_UNISCRIBE}

function Hex4(v: word): RawUtf8;
const
  HEX: array[0..15] of AnsiChar = '0123456789ABCDEF';
begin
  SetLength(result, 4);
  result[1] := HEX[v shr 12];
  result[2] := HEX[(v shr 8) and 15];
  result[3] := HEX[(v shr 4) and 15];
  result[4] := HEX[v and 15];
end;

{$ifdef FPC} // not in the Windows unit of FPC
function GetGlyphIndicesW(DC: HDC; Text: PWideChar; Count: integer;
  Glyphs: PWord; Flags: cardinal): cardinal; stdcall; external 'gdi32.dll';
{$endif FPC}

procedure TTestUiPdf.BidiEmbeddingOrder;
{$ifndef NO_USE_UNISCRIBE}
const
  // x RLO ab LRE cd PDF ef PDF z: the embedding levels 0 1 2 1 0, where
  // Uniscribe also sets the override bit of the state above the level bits
  TXT: array[0..14] of WideChar = ('x', ' ', WideChar($202E), 'a', 'b',
    WideChar($202A), 'c', 'd', WideChar($202C), 'e', 'f', WideChar($202C),
    ' ', 'z', #0);
  ECA: array[0..2] of WideChar = ('e', 'c', 'a');
var
  pdf: TPdfDocument;
  s: RawByteString;
  dc: HDC;
  font, old: HFONT;
  g: array[0..2] of word;
  p, pe, pc, pa: integer;
begin
  dc := CreateCompatibleDC(0);
  font := CreateFont(-100, 0, 0, 0, FW_NORMAL, 0, 0, 0, ANSI_CHARSET,
    OUT_DEFAULT_PRECIS, CLIP_DEFAULT_PRECIS, DEFAULT_QUALITY, 0, 'Arial');
  old := SelectObject(dc, font);
  GetGlyphIndicesW(dc, @ECA, 3, @g, 0);
  SelectObject(dc, old);
  DeleteObject(font);
  DeleteDC(dc);
  pdf := TPdfDocument.Create;
  try
    pdf.GeneratePDF15File := false;
    pdf.CompressionMethod := cmNone;
    pdf.UseUniscribe := true;
    pdf.AddPage;
    pdf.Canvas.SetFont('Arial', 10, []);
    pdf.Canvas.TextOutW(20, 700, @TXT);
    s := SavedPdf(pdf);
  finally
    pdf.Free;
  end;
  // visual order: x, then the runs ef, cd, ab - in the text object only
  p := PosEx('BT'#10, s);
  if not Check(p > 0, 'text object') then
    exit;
  s := copy(s, p, PosEx('ET'#10, s, p) - p);
  pe := PosEx(Hex4(g[0]), s);
  pc := PosEx(Hex4(g[1]), s);
  pa := PosEx(Hex4(g[2]), s);
  CheckUtf8((pe > 0) and
            (pe < pc) and
            (pc < pa), 'visual order ef, cd, ab: % % %', [pe, pc, pa]);
end;
{$else}
begin
end;
{$endif NO_USE_UNISCRIBE}

const
  EMF_SIZE = 100;
  EMF_WHITE = $ffffff;
  EMF_RED = $ff0000; // in a 32-bit DIB: BGRX

// the pixels of Emf converted by our own EMF+ conversion, on white
function EmfPlusPixels(Emf: HENHMETAFILE): TCardinalDynArray;
var
  dc: HDC;
  bmp, old: HBITMAP;
  bi: TBitmapInfo;
  bits: PCardinalArray;
  r: TRect;
  i: PtrInt;
begin
  result := nil;
  FillCharFast(bi, SizeOf(bi), 0);
  bi.bmiHeader.biSize := SizeOf(bi.bmiHeader);
  bi.bmiHeader.biWidth := EMF_SIZE;
  bi.bmiHeader.biHeight := -EMF_SIZE; // top-down
  bi.bmiHeader.biPlanes := 1;
  bi.bmiHeader.biBitCount := 32;
  dc := CreateCompatibleDC(0);
  bmp := CreateDIBSection(dc, bi, DIB_RGB_COLORS, pointer(bits), 0, 0);
  old := SelectObject(dc, bmp);
  try
    FillCharFast(bits^, EMF_SIZE * EMF_SIZE * 4, $ff);
    r.Left := 0; // not Rect(): a type of the windows unit on FPC
    r.Top := 0;
    r.Right := EMF_SIZE;
    r.Bottom := EMF_SIZE;
    DrawAntiAliased(Emf, EMF_SIZE, EMF_SIZE, dc, r, [ecoInternalConvert], smNone);
    GdiFlush;
    SetLength(result, EMF_SIZE * EMF_SIZE);
    for i := 0 to high(result) do
      result[i] := bits[i] and $ffffff;
  finally
    SelectObject(dc, old);
    DeleteObject(bmp);
    DeleteDC(dc);
    DeleteEnhMetaFile(Emf);
  end;
end;

// a metafile DC in advanced graphics mode, its brush red and its pen null
// - two black corners fix the bounds of the picture: the conversion draws
// the metafile scaled to them
function NewEmf: HDC;
begin
  result := CreateEnhMetaFileW(0, nil, nil, nil);
  SetGraphicsMode(result, GM_ADVANCED);
  SelectObject(result, GetStockObject(NULL_PEN));
  SelectObject(result, GetStockObject(BLACK_BRUSH));
  Rectangle(result, 0, 0, 2, 2);
  Rectangle(result, EMF_SIZE - 2, EMF_SIZE - 2, EMF_SIZE, EMF_SIZE);
  SelectObject(result, CreateSolidBrush(RGB(255, 0, 0)));
end;

// the bytes of a metafile; frees it
function EmfBits(Emf: HENHMETAFILE): RawByteString;
var
  n: cardinal;
begin
  n := GetEnhMetaFileBits(Emf, 0, nil);
  SetLength(result, n);
  GetEnhMetaFileBits(Emf, n, pointer(result));
  DeleteEnhMetaFile(Emf);
end;

// close a metafile DC of NewEmf, freeing the brush and pen it selected
function CloseEmf(DC: HDC): HENHMETAFILE;
var
  brush, pen: HGDIOBJ;
begin
  brush := SelectObject(DC, GetStockObject(WHITE_BRUSH));
  pen := SelectObject(DC, GetStockObject(NULL_PEN));
  result := CloseEnhMetaFile(DC);
  DeleteObject(brush); // a stock object is ignored
  DeleteObject(pen);
end;

procedure ScaleEmf(DC: HDC; Factor: single);
var
  xf: TXForm;
begin
  FillCharFast(xf, SizeOf(xf), 0);
  xf.eM11 := Factor;
  xf.eM22 := Factor;
  ModifyWorldTransform(DC, xf, MWT_LEFTMULTIPLY);
end;

function HasRed(const Pixels: TCardinalDynArray): boolean;
var
  i: PtrInt;
begin
  result := true;
  for i := 0 to high(Pixels) do
    if Pixels[i] = EMF_RED then
      exit;
  result := false;
end;

// true if both metafiles convert to the same pixels; frees them
function SameEmfPlus(Emf, Expected: HENHMETAFILE): boolean;
var
  a, b: TCardinalDynArray;
begin
  a := EmfPlusPixels(Emf);
  b := EmfPlusPixels(Expected);
  result := (a <> nil) and
            (length(a) = length(b)) and
            CompareMem(pointer(a), pointer(b), length(a) * 4) and
            HasRed(b); // not two blank pictures of a broken conversion
end;

// the box of the red pixels of the converted metafile; frees it
function RedBounds(Emf: HENHMETAFILE): TRect;
var
  px: TCardinalDynArray;
  x, y: integer;
begin
  px := EmfPlusPixels(Emf);
  result.Left := EMF_SIZE;
  result.Top := EMF_SIZE;
  result.Right := -1;
  result.Bottom := -1;
  for y := 0 to EMF_SIZE - 1 do
    for x := 0 to EMF_SIZE - 1 do
      if px[y * EMF_SIZE + x] = EMF_RED then
      begin
        if x < result.Left then
          result.Left := x;
        if x > result.Right then
          result.Right := x;
        if y < result.Top then
          result.Top := y;
        if y > result.Bottom then
          result.Bottom := y;
      end;
end;

// true if the red pixels of both metafiles have the same box, to one pixel
function SameRedBounds(Emf, Expected: HENHMETAFILE): boolean;
var
  a, b: TRect;
begin
  a := RedBounds(Emf);
  b := RedBounds(Expected);
  result := (a.Right >= 0) and
            (abs(a.Left - b.Left) <= 1) and
            (abs(a.Top - b.Top) <= 1) and
            (abs(a.Right - b.Right) <= 1) and
            (abs(a.Bottom - b.Bottom) <= 1);
end;

// how many pixels of the converted metafile are red; frees it
function RedPixels(Emf: HENHMETAFILE): integer;
var
  px: TCardinalDynArray;
  i: PtrInt;
begin
  px := EmfPlusPixels(Emf);
  result := 0;
  for i := 0 to high(px) do
    if px[i] = EMF_RED then
      inc(result);
end;

// the metafile of one red rectangle, nothing else
function RectangleEmf(Left, Top, Right, Bottom: integer): HENHMETAFILE;
var
  dc: HDC;
begin
  dc := NewEmf;
  Rectangle(dc, Left, Top, Right, Bottom);
  result := CloseEmf(dc);
end;

procedure TTestUiPdf.EmfPlusClipRestored;
var
  dc: HDC;
begin
  // the clip saved by SaveDC was set again under the transform RestoreDC
  // was leaving, so a scale of 1/16 left it 1/16 of its size
  if not Check(Gdip.Exists, 'GDI+') then
    exit;
  dc := NewEmf;
  IntersectClipRect(dc, 0, 0, EMF_SIZE, EMF_SIZE);
  SaveDC(dc);
  ScaleEmf(dc, 1 / 16);
  RestoreDC(dc, -1);
  Rectangle(dc, 0, 0, EMF_SIZE, EMF_SIZE);
  Check(SameEmfPlus(CloseEmf(dc), RectangleEmf(0, 0, EMF_SIZE, EMF_SIZE)),
    'drawn within the restored clip');
end;

procedure TTestUiPdf.EmfPlusRestoreDepth;
var
  dc: HDC;
begin
  // EMR_RESTOREDC restored one state whatever its iRelative
  if not Check(Gdip.Exists, 'GDI+') then
    exit;
  dc := NewEmf;
  SaveDC(dc);
  ScaleEmf(dc, 2);
  SaveDC(dc);
  ScaleEmf(dc, 2);
  RestoreDC(dc, -2); // back to the identity
  Rectangle(dc, 0, 0, 40, 40);
  Check(SameEmfPlus(CloseEmf(dc), RectangleEmf(0, 0, 40, 40)),
    'not scaled');
end;

procedure TTestUiPdf.EmfPlusNullPen;
const
  EMR_CREATEPEN_ = 38; // the record types, by number
  EMR_EXTCREATEPEN_ = 95;
var
  dc: HDC;
  lb: TLogBrush;
  bits: RawByteString;
  emf: HENHMETAFILE;
  o, n, patched: PtrInt;
begin
  // a PS_NULL pen was created as a solid one, of the colour and width given;
  // Windows records CreatePen(PS_NULL) as the stock NULL_PEN, so the style of
  // two solid pens is set to PS_NULL in the records
  if not Check(Gdip.Exists, 'GDI+') then
    exit;
  dc := NewEmf;
  SelectObject(dc, CreatePen(PS_SOLID, 10, RGB(255, 0, 0)));
  MoveToEx(dc, 0, 30, nil);
  LineTo(dc, EMF_SIZE, 30);
  lb.lbStyle := BS_SOLID;
  lb.lbColor := RGB(255, 0, 0);
  lb.lbHatch := 0;
  DeleteObject(SelectObject(dc, // the first pen
    ExtCreatePen(PS_GEOMETRIC or PS_SOLID, 10, lb, 0, nil)));
  MoveToEx(dc, 0, 70, nil);
  LineTo(dc, EMF_SIZE, 70);
  bits := EmfBits(CloseEmf(dc));
  o := 0;
  patched := 0;
  while o + 8 <= length(bits) do
  begin
    case PCardinal(@PByteArray(bits)[o])^ of
      EMR_CREATEPEN_: // lopn.lopnStyle at 12
        begin
          PCardinal(@PByteArray(bits)[o + 12])^ := PS_NULL;
          inc(patched);
        end;
      EMR_EXTCREATEPEN_: // elp.elpPenStyle at 28
        begin
          PCardinal(@PByteArray(bits)[o + 28])^ := PS_GEOMETRIC or PS_NULL;
          inc(patched);
        end;
    end;
    n := PCardinal(@PByteArray(bits)[o + 4])^;
    if n < 8 then
      break;
    inc(o, n);
  end;
  CheckEqual(patched, 2, 'both pens recorded');
  emf := SetEnhMetaFileBits(length(bits), pointer(bits));
  if Check(emf <> 0, 'the patched metafile') then
    CheckEqual(RedPixels(emf), 0, 'nothing drawn');
end;

// a metafile DC drawing twice the size of its logical units
function DoubledEmf: HDC;
begin
  result := NewEmf;
  SetMapMode(result, MM_ANISOTROPIC);
  SetWindowExtEx(result, 50, 50, nil);
  SetViewportExtEx(result, 100, 100, nil);
end;

procedure TTestUiPdf.EmfPlusViewportOrigin;
var
  dc, expected: HDC;
begin
  // the viewport origin was taken in logical units: ViewOrg * Win / View
  // instead of ViewOrg - WinOrg * View / Win; compared with the same
  // rectangle moved by the logical units of the origin, rounded alike
  if not Check(Gdip.Exists, 'GDI+') then
    exit;
  dc := DoubledEmf;
  SetViewportOrgEx(dc, 30, 30, nil);
  Rectangle(dc, 0, 0, 20, 20); // the device pixels 30..70
  expected := DoubledEmf;
  Rectangle(expected, 15, 15, 35, 35);
  // GDI rounds the recorded right and bottom edges in logical units, so
  // the two may differ by one device pixel there: without the fix they are
  // 15 apart
  Check(SameRedBounds(CloseEmf(dc), CloseEmf(expected)),
    'at the viewport origin');
end;

procedure TTestUiPdf.EmfPlusPlaybackOrder;
var
  dc, expected: HDC;
begin
  // the transform EnumEnhMetaFile sets on the target - the bounds of the
  // drawing mapped to the picture - was applied before the window/viewport
  // mapping, not after it; without corners, the bounds are those of the
  // rectangle, and the same rectangle drawn in device units must match
  if not Check(Gdip.Exists, 'GDI+') then
    exit;
  dc := CreateEnhMetaFileW(0, nil, nil, nil);
  SelectObject(dc, GetStockObject(NULL_PEN));
  SelectObject(dc, CreateSolidBrush(RGB(255, 0, 0)));
  SetMapMode(dc, MM_ANISOTROPIC);
  SetWindowExtEx(dc, 50, 50, nil);
  SetViewportExtEx(dc, 100, 100, nil);
  SetViewportOrgEx(dc, 30, 30, nil);
  Rectangle(dc, 0, 0, 20, 20); // the device pixels 30..70
  expected := CreateEnhMetaFileW(0, nil, nil, nil);
  SelectObject(expected, GetStockObject(NULL_PEN));
  SelectObject(expected, CreateSolidBrush(RGB(255, 0, 0)));
  Rectangle(expected, 30, 30, 70, 70);
  Check(SameRedBounds(CloseEmf(dc), CloseEmf(expected)), 'mapped, then played');
end;

procedure TTestUiPdf.EmfPlusWindowOrigin;
var
  dc, expected: HDC;
begin
  // the window origin was rounded to device units before the playback
  // transform scaled it: with a third of the size and no corners, the
  // drawing is scaled 10 times to the picture, 2 / 3 rounded to 1 is 3 pixels
  // off
  if not Check(Gdip.Exists, 'GDI+') then
    exit;
  dc := CreateEnhMetaFileW(0, nil, nil, nil);
  SelectObject(dc, GetStockObject(NULL_PEN));
  SelectObject(dc, CreateSolidBrush(RGB(255, 0, 0)));
  SetMapMode(dc, MM_ANISOTROPIC);
  SetWindowExtEx(dc, 300, 300, nil);
  SetViewportExtEx(dc, 100, 100, nil);
  SetWindowOrgEx(dc, 2, 2, nil);
  Rectangle(dc, 2, 2, 32, 32); // the device pixels 0..10
  expected := CreateEnhMetaFileW(0, nil, nil, nil);
  SelectObject(expected, GetStockObject(NULL_PEN));
  SelectObject(expected, CreateSolidBrush(RGB(255, 0, 0)));
  Rectangle(expected, 0, 0, 10, 10);
  Check(SameRedBounds(CloseEmf(dc), CloseEmf(expected)), 'not rounded');
end;

procedure TTestUiPdf.EmfPlusRecordLayout;
var
  dc: HDC;
  lb: TLogBrush;
begin
  // FPC 3.2.2 declares EMR_CREATEBRUSHINDIRECT and EMR_EXTCREATEPEN with the
  // native LOGBRUSH and EXTLOGPEN, whose ULONG_PTR hatch moves the fields on
  // Win64: every brush and extended pen was read black
  if not Check(Gdip.Exists, 'GDI+') then
    exit;
  Check(RedPixels(RectangleEmf(10, 10, 50, 50)) > 0, 'the brush colour');
  dc := NewEmf;
  lb.lbStyle := BS_SOLID;
  lb.lbColor := RGB(255, 0, 0);
  lb.lbHatch := 0;
  DeleteObject(SelectObject(dc, // the null pen of NewEmf is a stock object
    ExtCreatePen(PS_GEOMETRIC or PS_SOLID, 10, lb, 0, nil)));
  MoveToEx(dc, 10, 50, nil);
  LineTo(dc, 90, 50);
  Check(RedPixels(CloseEmf(dc)) > 0, 'the extended pen colour');
end;

const
  // the record types, by number: the windows unit of FPC lacks some names
  R_POLYPOLYLINE = 7;
  R_SAVEDC = 33;
  R_RESTOREDC = 34;
  R_SELECTOBJECT = 37;
  R_EXTCREATEFONTINDIRECTW = 82;
  R_CREATEBRUSHINDIRECT = 39;
  R_STRETCHDIBITS = 81;
  R_EXTTEXTOUTA = 83;
  R_EXTTEXTOUTW = 84;
  R_POLYPOLYLINE16 = 90;
  R_POLYPOLYGON16 = 91;
  R_EXTCREATEPEN = 95;
  R_ALPHABLEND = 114;

// AlphaBlend under its gdi32 name: the windows unit of FPC lacks it
function GdiAlphaBlend(Dest: HDC; X, Y, W, H: integer; Src: HDC;
  XS, YS, WS, HS: integer; Blend: DWord): BOOL; stdcall; external 'gdi32.dll';

// the bytes of a metafile, as GetEnhMetaFileBits gives them
function MetaFileBytes(Mf: TMetaFile): RawByteString;
var
  n: cardinal;
begin
  n := GetEnhMetaFileBits(Mf.Handle, 0, nil);
  SetLength(result, n);
  if n > 0 then
    GetEnhMetaFileBits(Mf.Handle, n, pointer(result));
end;

// the offsets of the records of type RecType in the bytes of a metafile
function EmfRecords(const Bytes: RawByteString; RecType: cardinal): TIntegerDynArray;
var
  o, n: PtrInt;
begin
  result := nil;
  o := 0;
  while o + 8 <= length(Bytes) do
  begin
    if PCardinal(@PByteArray(Bytes)[o])^ = RecType then
    begin
      n := length(result);
      SetLength(result, n + 1);
      result[n] := o;
    end;
    n := PCardinal(@PByteArray(Bytes)[o + 4])^;
    if n < 8 then
      break;
    inc(o, n);
  end;
end;

// the metafile rendered into one page of an uncompressed PDF
function RenderedEmf(Mf: TMetaFile; PxX: integer = 0; PxY: integer = 0;
  TextClipping: TPdfCanvasRenderMetaFileTextClipping = tcAlwaysClip;
  ScaleX: single = 1; ScaleY: single = 1): RawUtf8;
var
  doc: TPdfDocumentGdi;
begin
  doc := TPdfDocumentGdi.Create;
  try
    doc.Info.CreationDate := FIXED_DATE;
    doc.ScreenLogPixels := 96; // the coordinates the checks expect, any screen
    doc.CompressionMethod := cmNone;
    doc.EmbeddedTTF := false;
    doc.StandardFontsReplace := true;
    TPdfDocumentAccess(TPdfDocument(doc)).fPrinterPxPerInch.X := PxX;
    TPdfDocumentAccess(TPdfDocument(doc)).fPrinterPxPerInch.Y := PxY;
    doc.AddPage;
    RenderMetaFile(doc.Canvas, Mf, ScaleX, ScaleY, 0, 0,
      tpSetTextJustification, 99, 101, TextClipping);
    result := SavedPdf(doc);
  finally
    doc.Free;
  end;
end;

// the operands of the last Op (' rg', ' Tm') before Marker in the content
function OperandsBefore(const Txt, Marker, Op: RawUtf8): RawUtf8;
var
  p, i, j, k: PtrInt;
begin
  result := '';
  p := PosEx(Marker, Txt);
  i := 1;
  repeat
    j := PosEx(Op, Txt, i);
    if (j = 0) or
       (j > p) then
      break;
    i := j + length(Op);
    k := j;
    while (k > 1) and
          not (Txt[k - 1] in [#10, #13]) do
      dec(k);
    result := copy(Txt, k, j - k);
  until false;
end;

function BinaryOf(const B: array of byte): RawByteString;
begin
  FastSetRawByteString(result, @B[0], length(B));
end;

procedure TTestUiPdf.EmfAlphaBlendOpaque;
var
  mf: TMetaFile;
  mc: TMetaFileCanvas;
  mem: HDC;
  bmp, old: HBITMAP;
  bi: TBitmapInfo;
  bits: PCardinalArray;
  txt: RawUtf8;
  i: integer;
begin
  { the BLENDFUNCTION of EMR_ALPHABLEND was taken as the transparent colour:
    the usual AC_SRC_OVER with SourceConstantAlpha 255 is $00FF0000, blue }
  mf := TMetaFile.Create;
  try
    mf.Width := 100;
    mf.Height := 100;
    mc := TMetaFileCanvas.Create(mf, 0);
    try
      // a 32-bit DIB of blue pixels, whatever the depth of the screen
      FillChar(bi, SizeOf(bi), 0);
      bi.bmiHeader.biSize := SizeOf(bi.bmiHeader);
      bi.bmiHeader.biWidth := 8;
      bi.bmiHeader.biHeight := 8;
      bi.bmiHeader.biPlanes := 1;
      bi.bmiHeader.biBitCount := 32;
      mem := CreateCompatibleDC(0);
      bmp := CreateDIBSection(mem, bi, DIB_RGB_COLORS, pointer(bits), 0, 0);
      for i := 0 to 63 do
        bits[i] := $000000ff; // BGRX: blue
      old := SelectObject(mem, bmp);
      GdiAlphaBlend(mc.Handle, 10, 10, 64, 64, mem, 0, 0, 8, 8, $00FF0000);
      SelectObject(mem, old);
      DeleteObject(bmp);
      DeleteDC(mem);
    finally
      mc.Free;
    end;
    CheckEqual(length(EmfRecords(MetaFileBytes(mf), R_ALPHABLEND)), 1,
      'recorded as EMR_ALPHABLEND');
    txt := RenderedEmf(mf);
  finally
    mf.Free;
  end;
  CheckEqual(CountOccurrences('/Subtype/Image', txt), 1, 'the bitmap');
  CheckEqual(CountOccurrences('/Mask', txt), 0, 'no colour key');
end;

procedure TTestUiPdf.EmfPolyPolylineOpen;
var
  mf: TMetaFile;
  mc: TMetaFileCanvas;
  pts: array[0..5] of TPoint;
  lines: array[0..1] of DWord;
  polys: array[0..1] of integer;
  bytes: RawByteString;
  txt: RawUtf8;
  i: integer;
begin
  { every polyline of EMR_POLYPOLYLINE/16 got a segment back to its first
    point; a polygon keeps it }
  mf := TMetaFile.Create;
  try
    mf.Width := 400;
    mf.Height := 400;
    mc := TMetaFileCanvas.Create(mf, 0);
    try
      lines[0] := 3;
      lines[1] := 3;
      polys[0] := 3;
      polys[1] := 3;
      for i := 0 to 5 do
      begin
        pts[i].X := 20 + i * 30;
        pts[i].Y := 20 + (i and 1) * 40;
      end;
      PolyPolyline(mc.Handle, pts[0], lines[0], 2); // 16-bit coordinates
      for i := 0 to 5 do
        inc(pts[i].Y, 100);
      PolyPolygon(mc.Handle, pts[0], polys[0], 2);
      for i := 0 to 5 do
        pts[i].X := 40000 + i * 30; // past 16 bits: the 32-bit record
      PolyPolyline(mc.Handle, pts[0], lines[0], 2);
    finally
      mc.Free;
    end;
    bytes := MetaFileBytes(mf);
    CheckEqual(length(EmfRecords(bytes, R_POLYPOLYLINE16)), 1, 'EMR_POLYPOLYLINE16');
    CheckEqual(length(EmfRecords(bytes, R_POLYPOLYLINE)), 1, 'EMR_POLYPOLYLINE');
    CheckEqual(length(EmfRecords(bytes, R_POLYPOLYGON16)), 1, 'EMR_POLYPOLYGON16');
    txt := RenderedEmf(mf);
  finally
    mf.Free;
  end;
  // two open polylines of two segments in each record, two closed triangles
  CheckEqual(CountOccurrences(' l'#10, txt), 2 * 2 + 2 * 2 + 2 * 3, 'line segments');
end;

procedure TTestUiPdf.EmfRestoreDCDepth;
var
  mf: TMetaFile;
  mc: TMetaFileCanvas;
  bytes: RawByteString;
  recs: TIntegerDynArray;
  txt, rel: RawUtf8;
  i: integer;

  procedure Text(Y: integer; const Value: WideString);
  begin
    TextOutW(mc.Handle, 10, Y, pointer(Value), length(Value));
  end;

begin
  { EMR_RESTOREDC popped one state whatever its iRelative, and the saved
    states were an array of 32 guarded by Assert only }
  mf := TMetaFile.Create;
  try
    mf.Width := 400;
    mf.Height := 400;
    mc := TMetaFileCanvas.Create(mf, 0);
    try
      SetTextColor(mc.Handle, RGB(255, 0, 0));
      SaveDC(mc.Handle);
      SetTextColor(mc.Handle, RGB(0, 255, 0));
      SaveDC(mc.Handle);
      SetTextColor(mc.Handle, RGB(0, 0, 255));
      RestoreDC(mc.Handle, -2); // back to red
      Text(10, 'Red');
      for i := 1 to 40 do
      begin
        SetTextColor(mc.Handle, RGB(i * 6, 0, 0));
        if i = 37 then
          Text(40, 'Level');
        SaveDC(mc.Handle);
      end;
      RestoreDC(mc.Handle, -4); // the state saved after Level
      Text(70, 'Deep');
    finally
      mc.Free;
    end;
    bytes := MetaFileBytes(mf);
    CheckEqual(length(EmfRecords(bytes, R_SAVEDC)), 42, 'the saves');
    recs := EmfRecords(bytes, R_RESTOREDC); // the canvas adds one of its own
    rel := '';
    for i := 0 to high(recs) do
      rel := rel + Int32ToUtf8(PInteger(@PByteArray(bytes)[recs[i] + 8])^) + ' ';
    Check(PosEx('-2 -4 ', rel) = 1, 'the restores');
    txt := RenderedEmf(mf);
  finally
    mf.Free;
  end;
  CheckEqual(OperandsBefore(txt, '(Red)', ' rg'), '1 0 0', 'RestoreDC(-2)');
  Check(OperandsBefore(txt, '(Level)', ' rg') <> '', 'the colour of level 37');
  CheckEqual(OperandsBefore(txt, '(Deep)', ' rg'),
    OperandsBefore(txt, '(Level)', ' rg'), 'restored past 32 states');
end;

procedure TTestUiPdf.EmfScaledRotation;
var
  mf: TMetaFile;
  mc: TMetaFileCanvas;
  xf: TXForm;
  txt, m: RawUtf8;
  raised: boolean;
begin
  { ScaleMatrix took ArcSin(eM12) and TextOut ArcCos(eM11): with a rotation
    scaled by 2 both get a value past 1 and raise (Delphi) or give NaN (FPC) }
  mf := TMetaFile.Create;
  try
    mf.Width := 400;
    mf.Height := 400;
    mc := TMetaFileCanvas.Create(mf, 0);
    try
      mc.Font.Name := 'Arial';
      mc.Font.Size := 10;
      SetGraphicsMode(mc.Handle, GM_ADVANCED);
      FillChar(xf, SizeOf(xf), 0);
      xf.eM12 := 2; // 90 degrees, twice the size
      xf.eM21 := -2;
      xf.eDx := 200;
      SetWorldTransform(mc.Handle, xf);
      mc.TextOut(10, 10, 'Ninety');
      xf.eM11 := -2; // 180 degrees, twice the size
      xf.eM12 := 0;
      xf.eM21 := 0;
      xf.eM22 := -2;
      xf.eDx := 300;
      xf.eDy := 300;
      SetWorldTransform(mc.Handle, xf);
      mc.TextOut(10, 10, 'Turned');
    finally
      mc.Free;
    end;
    raised := false;
    try
      txt := RenderedEmf(mf);
    except
      raised := true;
    end;
  finally
    mf.Free;
  end;
  Check(not raised, 'rendered');
  Check(PosEx('(Ninety)', txt) > 0, 'the text at 90 degrees');
  Check(PosEx('(Turned)', txt) > 0, 'the text at 180 degrees');
  // FPC's ArcCos(-2) is NaN: the text took the negated matrix, drawn upright
  m := OperandsBefore(txt, '(Turned)', ' Tm');
  Check((m <> '') and (m[1] = '-'), 'turned by 180 degrees: ' + Utf8ToString(m));
end;

procedure TTestUiPdf.EmfAnsiText;
var
  mf: TMetaFile;
  mc: TMetaFileCanvas;
  bytes: RawByteString;
  recs: TIntegerDynArray;
  w, a: RawUtf8;
  i: integer;

  // draw Codes at Y in an Arial of CharSet
  procedure Text(Y, CharSet: integer; const Codes: array of word);
  var
    lf: TLogFontW;
    f, old: HFONT;
    ws: WideString;
    c: integer;
  begin
    FillChar(lf, SizeOf(lf), 0);
    lf.lfHeight := -16;
    lf.lfCharSet := CharSet;
    Utf8ToWideChar(@lf.lfFaceName, 'Arial');
    f := CreateFontIndirectW(lf);
    old := SelectObject(mc.Handle, f);
    SetLength(ws, length(Codes));
    for c := 0 to high(Codes) do
      ws[c + 1] := WideChar(Codes[c]);
    TextOutW(mc.Handle, 10, Y, pointer(ws), length(ws));
    SelectObject(mc.Handle, old);
    DeleteObject(f);
  end;

  // the W record at o as an A record of Ansi, its UTF-16 zeroed past the bytes
  procedure ToAnsi(o: integer; const Ansi: RawByteString);
  var
    str: PtrInt;
  begin
    PCardinal(@PByteArray(bytes)[o])^ := R_EXTTEXTOUTA;
    // EMRTEXT.nChars at 44, offString at 48 of the record: room for 4 bytes
    PCardinal(@PByteArray(bytes)[o + 44])^ := length(Ansi);
    str := o + PInteger(@PByteArray(bytes)[o + 48])^;
    FillChar(PByteArray(bytes)[str], 4, 0);
    MoveFast(pointer(Ansi)^, PByteArray(bytes)[str], length(Ansi));
  end;

  // a dx of 100 per byte after the 4 bytes of the A record at o, which held
  // the UTF-16 and the dx of 3 WideChars: wider than the text, so it is used
  procedure WideDx(o: integer);
  var
    j, str: PtrInt;
  begin
    str := PInteger(@PByteArray(bytes)[o + 48])^;
    PInteger(@PByteArray(bytes)[o + 72])^ := str + 4; // EMRTEXT.offDx
    for j := 0 to 3 do
      PInteger(@PByteArray(bytes)[o + str + 4 + j * 4])^ := 100;
  end;

begin
  { EMR_EXTTEXTOUTA went through the Unicode path: its bytes were read as
    WideChars, twice as many as the record holds. Windows records ExtTextOutA
    as EMR_EXTTEXTOUTW, so the A records are made from W ones, in the ANSI
    code page, in the one of a Greek font and in Shift-JIS, three characters
    of four bytes. The W records lose their dx, which an A record has per
    byte: the Shift-JIS one gets a dx of 4 entries, which cannot fit its 3
    WideChars and is dropped - all draw by the measured text }
  mf := TMetaFile.Create;
  try
    mf.Width := 400;
    mf.Height := 400;
    mc := TMetaFileCanvas.Create(mf, 0);
    try
      Text(10, ANSI_CHARSET, [ord('A'), ord('b')]);
      Text(40, GREEK_CHARSET, [$03B1, $03B2]); // alpha beta
      Text(70, SHIFTJIS_CHARSET, [ord('A'), $3042, ord('B')]); // hiragana a
    finally
      mc.Free;
    end;
    bytes := MetaFileBytes(mf);
    recs := EmfRecords(bytes, R_EXTTEXTOUTW);
    if CheckEqual(length(recs), 3, 'three W records') then
    begin
      for i := 0 to 2 do
      begin
        CheckEqual(PCardinal(@PByteArray(bytes)[recs[i] + 44])^, 2 + i shr 1,
          'the characters');
        PCardinal(@PByteArray(bytes)[recs[i] + 72])^ := 0; // EMRTEXT.offDx
      end;
      mf.Handle := SetEnhMetaFileBits(length(bytes), pointer(bytes));
      w := RenderedEmf(mf);
      ToAnsi(recs[0], 'Ab');
      ToAnsi(recs[1], BinaryOf([$E1, $E2])); // code page 1253
      ToAnsi(recs[2], BinaryOf([ord('A'), $82, $A0, ord('B')])); // code page 932
      WideDx(recs[2]);
      mf.Handle := SetEnhMetaFileBits(length(bytes), pointer(bytes));
      a := RenderedEmf(mf);
    end;
  finally
    mf.Free;
  end;
  Check(w <> '', 'the W metafile rendered');
  CheckEqual(a, w, 'the A records draw as the W ones');
end;

procedure TTestUiPdf.EmfAnsiStockFont;
const
  ANSI: array[0..1] of byte = ($E1, $E2);
var
  mf: TMetaFile;
  mc: TMetaFileCanvas;
  lf: TLogFontW;
  f, old: HFONT;
  bytes: RawByteString;
  recs: TIntegerDynArray;
  w, a: RawUtf8;
  str: PtrInt;
  i, stock: integer;

  // the bytes as CodePage reads them, drawn as a W record after the stock
  // font - one character on a DBCS code page (932, 936, 950)
  procedure Text(Y: integer; StockFont, CodePage: cardinal);
  var
    ws: array[0..1] of WideChar;
    n: integer;
  begin
    SelectObject(mc.Handle, GetStockObject(StockFont));
    n := MultiByteToWideChar(CodePage, 0, @ANSI, 2, @ws, 2);
    TextOutW(mc.Handle, 10, Y, @ws, n);
  end;

begin
  { a stock font selected after a font of the metafile kept the code page of
    that font: an EMR_EXTTEXTOUTA drawn then decoded its bytes in it, not in
    the code page of the stock font - the system one, the OEM one for
    OEM_FIXED_FONT }
  mf := TMetaFile.Create;
  try
    mf.Width := 400;
    mf.Height := 400;
    mc := TMetaFileCanvas.Create(mf, 0);
    try
      FillChar(lf, SizeOf(lf), 0);
      lf.lfHeight := -16;
      lf.lfCharSet := GREEK_CHARSET;
      Utf8ToWideChar(@lf.lfFaceName, 'Arial');
      f := CreateFontIndirectW(lf);
      old := SelectObject(mc.Handle, f);
      Text(10, SYSTEM_FONT, CP_ACP);
      SelectObject(mc.Handle, f);
      Text(40, OEM_FIXED_FONT, CP_OEMCP);
      SelectObject(mc.Handle, old);
      DeleteObject(f);
    finally
      mc.Free;
    end;
    bytes := MetaFileBytes(mf);
    recs := EmfRecords(bytes, R_SELECTOBJECT);
    stock := 0; // the VCL canvas may select a stock font of its own
    for i := 0 to high(recs) do
      case PCardinal(@PByteArray(bytes)[recs[i] + 8])^ of
        $80000000 + SYSTEM_FONT:
          stock := stock or 1;
        $80000000 + OEM_FIXED_FONT:
          stock := stock or 2;
      end;
    CheckEqual(stock, 3, 'both stock fonts selected');
    recs := EmfRecords(bytes, R_EXTTEXTOUTW);
    if CheckEqual(length(recs), 2, 'two W records') then
    begin
      for i := 0 to 1 do
        PCardinal(@PByteArray(bytes)[recs[i] + 72])^ := 0; // no dx: see EmfAnsiText
      mf.Handle := SetEnhMetaFileBits(length(bytes), pointer(bytes));
      w := RenderedEmf(mf);
      // the W records as A records of the two bytes
      for i := 0 to 1 do
      begin
        PCardinal(@PByteArray(bytes)[recs[i]])^ := R_EXTTEXTOUTA;
        PCardinal(@PByteArray(bytes)[recs[i] + 44])^ := 2; // EMRTEXT.nChars
        str := recs[i] + PInteger(@PByteArray(bytes)[recs[i] + 48])^;
        FillChar(PByteArray(bytes)[str], 4, 0);
        MoveFast(ANSI, PByteArray(bytes)[str], 2);
      end;
      mf.Handle := SetEnhMetaFileBits(length(bytes), pointer(bytes));
      a := RenderedEmf(mf);
    end;
  finally
    mf.Free;
  end;
  Check(w <> '', 'the W metafile rendered');
  CheckEqual(a, w, 'decoded in the code page of the stock font');
end;

procedure TTestUiPdf.EmfStockCodePages;
begin
  { ANSI_FIXED_FONT and ANSI_VAR_FONT got CP_ACP, though their charset is
    ANSI_CHARSET, cp1252: the decoded text differs only where the system
    code page is not 1252, the code page everywhere }
  CheckEqual(StockFontCodePage(ANSI_VAR_FONT), 1252, 'ANSI_VAR_FONT');
  CheckEqual(StockFontCodePage(ANSI_FIXED_FONT), 1252, 'ANSI_FIXED_FONT');
  // OEM_CHARSET, or the charset of an East Asian system
  Check((StockFontCodePage(OEM_FIXED_FONT) = CP_OEMCP) or
        (StockFontCodePage(OEM_FIXED_FONT) = GetOEMCP), 'OEM_FIXED_FONT');
  CheckEqual(FontCharSetCodePage(DEFAULT_CHARSET), CP_ACP, 'DEFAULT_CHARSET');
  CheckEqual(FontCharSetCodePage(GREEK_CHARSET), 1253, 'GREEK_CHARSET');
  CheckEqual(FontCharSetCodePage(CHINESEBIG5_CHARSET), 950, 'BIG5');
  CheckEqual(StockFontCodePage(BLACK_BRUSH), CP_ACP, 'no font');
end;

procedure TTestUiPdf.EmfDIBitsKept;
var
  mf: TMetaFile;
  mc: TMetaFileCanvas;
  xf: TXForm;
  bmi: TBitmapInfo;
  pix: array[0..15] of cardinal;
  before: RawByteString;
  first, second: RawUtf8;
  i: integer;
begin
  { with eM22 < 0, EMR_STRETCHDIBITS negated biHeight inside the record,
    which EnumEnhMetaFile hands out read-only: a second rendering of the same
    metafile drew the bitmap the other way round }
  mf := TMetaFile.Create;
  try
    mf.Width := 200;
    mf.Height := 200;
    mc := TMetaFileCanvas.Create(mf, 0);
    try
      SetGraphicsMode(mc.Handle, GM_ADVANCED);
      FillChar(xf, SizeOf(xf), 0);
      xf.eM11 := 1;
      xf.eM22 := -1;
      xf.eDy := 150;
      SetWorldTransform(mc.Handle, xf);
      FillChar(bmi, SizeOf(bmi), 0);
      bmi.bmiHeader.biSize := SizeOf(bmi.bmiHeader);
      bmi.bmiHeader.biWidth := 4;
      bmi.bmiHeader.biHeight := 4;
      bmi.bmiHeader.biPlanes := 1;
      bmi.bmiHeader.biBitCount := 32;
      for i := 0 to high(pix) do
        pix[i] := cardinal(i) * $00101010; // a top-bottom gradient
      StretchDIBits(mc.Handle, 10, 10, 64, 64, 0, 0, 4, 4, @pix, bmi,
        DIB_RGB_COLORS, SRCCOPY);
    finally
      mc.Free;
    end;
    before := MetaFileBytes(mf);
    CheckEqual(length(EmfRecords(before, R_STRETCHDIBITS)), 1,
      'recorded as EMR_STRETCHDIBITS');
    first := RenderedEmf(mf);
    second := RenderedEmf(mf);
    Check(MetaFileBytes(mf) = before, 'the metafile unchanged');
  finally
    mf.Free;
  end;
  CheckEqual(CountOccurrences('/Subtype/Image', first), 1, 'the bitmap');
  CheckEqual(second, first, 'drawn the same twice');
end;

procedure TTestUiPdf.EmfBitmapPixels;
var
  mf: TMetaFile;
  mc: TMetaFileCanvas;
  bmi: TBitmapInfo;
  pix: array[0..15] of cardinal;
  pdf: RawUtf8;
  p, i: integer;
begin
  { the bitmap pixels must reach the PDF image: on FPC/LCL, StretchDIBits()
    resolved to the widgetset stub and the GDI-drawn pixels never reached
    the TBitmap RawImage read through ScanLine, so it came out all black }
  mf := TMetaFile.Create;
  try
    mf.Width := 100;
    mf.Height := 100;
    mc := TMetaFileCanvas.Create(mf, 0);
    try
      FillChar(bmi, SizeOf(bmi), 0);
      bmi.bmiHeader.biSize := SizeOf(bmi.bmiHeader);
      bmi.bmiHeader.biWidth := 4;
      bmi.bmiHeader.biHeight := 4;
      bmi.bmiHeader.biPlanes := 1;
      bmi.bmiHeader.biBitCount := 32;
      for i := 0 to high(pix) do
        if (i mod 4) < 2 then
          pix[i] := $00FF0000 // BGRX: red
        else
          pix[i] := $000000FF; // BGRX: blue
      StretchDIBits(mc.Handle, 10, 10, 4, 4, 0, 0, 4, 4, @pix, bmi,
        DIB_RGB_COLORS, SRCCOPY);
    finally
      mc.Free;
    end;
    pdf := RenderedEmf(mf);
  finally
    mf.Free;
  end;
  CheckEqual(CountOccurrences('/Subtype/Image', pdf), 1, 'the bitmap');
  // RenderedEmf uses cmNone: the image stream is the raw 4x4 RGB bitmap
  p := PosEx('/Subtype/Image', pdf);
  p := PosEx('stream'#10, pdf, p);
  Check(p > 0, 'image stream');
  inc(p, length('stream'#10));
  CheckEqual(copy(pdf, p, 48), BinaryOf([
    $FF, $00, $00, $FF, $00, $00, $00, $00, $FF, $00, $00, $FF,
    $FF, $00, $00, $FF, $00, $00, $00, $00, $FF, $00, $00, $FF,
    $FF, $00, $00, $FF, $00, $00, $00, $00, $FF, $00, $00, $FF,
    $FF, $00, $00, $FF, $00, $00, $00, $00, $FF, $00, $00, $FF]),
    'bitmap RGB pixels');
end;

procedure TTestUiPdf.EmfPrinterResZero;
var
  mf: TMetaFile;
  mc: TMetaFileCanvas;
  auto, zero: RawUtf8;
  raised: boolean;
begin
  { MM_ISOTROPIC divides by the printer resolution: one of 0 - a printer DC
    that failed - was kept, as only its X was checked }
  mf := TMetaFile.Create;
  try
    mf.Width := 400;
    mf.Height := 400;
    mc := TMetaFileCanvas.Create(mf, 0);
    try
      SetMapMode(mc.Handle, MM_ISOTROPIC);
      SetWindowExtEx(mc.Handle, 1000, 1000, nil);
      SetViewportExtEx(mc.Handle, 300, 300, nil);
      Rectangle(mc.Handle, 100, 100, 600, 400);
    finally
      mc.Free;
    end;
    auto := RenderedEmf(mf); // the resolution asked from the printer
    raised := false;
    try
      zero := RenderedEmf(mf, 300, 0);
    except
      raised := true;
    end;
  finally
    mf.Free;
  end;
  Check(not raised, 'rendered with a resolution of 0');
  Check(auto <> '', 'rendered');
  CheckEqual(zero, auto, 'asked again');
end;

procedure TTestUiPdf.ReducedFontSearchFields;
{$ifndef NO_USE_UNISCRIBE}

  procedure InCollection(const Name: RawUtf8); // from a .ttc file
  const
    TE: array[0..1] of WideChar = (WideChar($30c6), #0); // a katakana
  var
    pdf: TPdfDocumentAccess;
    s: RawByteString;
    font, loca, i: PtrInt;
    glyph: word;

    function Table(const Tag: RawByteString): PtrInt; // its position in s
    begin
      result := PosEx(Tag, s, font); // listed before any table content
      if result > 0 then
        result := font + PtrInt(bswap32(PCardinal(@s[result + 8])^));
    end;

  begin
    pdf := TPdfDocumentAccess.Create(false, 1252);
    try
      if pdf.GetTrueTypeFontIndex(Name) < 0 then
      begin
        CheckUtf8(true, 'no %', [Name]);
        exit;
      end;
      pdf.GeneratePdf15File := false;
      pdf.CompressionMethod := cmNone;
      pdf.EmbeddedTtf := true;
      pdf.AddPage;
      pdf.Canvas.SetFont(Name, 10, [], DEFAULT_CHARSET);
      pdf.Canvas.TextOutW(20, 700, @TE);
      s := SavedPdf(pdf);
    finally
      pdf.Free;
    end;
    // the embedded subset should have the outline of the glyph which is shown
    i := PosEx('> Tj', s);
    font := PosEx('stream'#10, s, PosEx('/Length1 ', s)) + 7;
    loca := Table('loca');
    if not Check((i > 4) and
                 HexDisplayToBin(@s[i - 4], @glyph, SizeOf(glyph)) and
                 (glyph <> 0) and
                 (loca > 0), 'tables') then
      exit;
    i := 4;
    if s[Table('head') + 51] = #0 then
      i := 2; // indexToLocFormat of 16-bit offsets
    inc(loca, glyph * i);
    CheckUtf8(not CompareMem(@s[loca], @s[loca + i], i),
      'outline in %', [Name]);
  end;

var
  pdf: TPdfDocument;
  s: RawByteString;
  hex: RawUtf8;
  p: integer;
begin
  InCollection('MS PGothic');
  InCollection('Yu Gothic UI');
  { ReduceTTF wrote the binary search fields of ten tables whatever their
    number: Mongolian Baiti has no 'cvt ', its subset keeps nine tables }
  pdf := TPdfDocument.Create;
  try
    if TPdfDocumentAccess(pdf).GetTrueTypeFontIndex('Mongolian Baiti') < 0 then
    begin
      Check(true, 'no Mongolian Baiti');
      exit;
    end;
    pdf.GeneratePDF15File := false;
    pdf.CompressionMethod := cmNone;
    pdf.EmbeddedTtf := true;
    pdf.AddPage;
    pdf.Canvas.SetFont('Mongolian Baiti', 10, []);
    pdf.Canvas.TextOut(20, 700, 'Hello');
    s := SavedPdf(pdf);
  finally
    pdf.Free;
  end;
  p := PosEx('/Length1 ', s);
  if not Check(p > 0, 'FontFile2') then
    exit;
  p := PosEx('stream', s, p);
  if not Check(p > 0, 'stream') then
    exit;
  inc(p, 6);
  if s[p] = #13 then
    inc(p);
  inc(p); // #10
  // numTables 9, searchRange 128, entrySelector 3, rangeShift 16
  hex := mormot.core.text.BinToHex(copy(s, p + 4, 8));
  CheckMatchAny(hex, ['0009008000030010', '000A008000030020'],
    true, true, 'nine tables');
end;
{$else}
begin
end;
{$endif NO_USE_UNISCRIBE}

procedure TTestUiPdf.EmfRecordLayout;
var
  mf: TMetaFile;
  mc: TMetaFileCanvas;
  lb: TLogBrush;
  bytes: RawByteString;
  txt: RawUtf8;
begin
  { the windows unit of FPC 3.2.2 declares EMR_CREATEBRUSHINDIRECT and
    EMR_EXTCREATEPEN with the native LOGBRUSH and EXTLOGPEN, whose ULONG_PTR
    hatch moves the fields on Win64: every brush and extended pen was black }
  mf := TMetaFile.Create;
  try
    mf.Width := 100;
    mf.Height := 100;
    mc := TMetaFileCanvas.Create(mf, 0);
    try
      DeleteObject(SelectObject(mc.Handle, CreateSolidBrush(RGB(255, 0, 0))));
      Rectangle(mc.Handle, 10, 10, 50, 50);
      lb.lbStyle := BS_SOLID;
      lb.lbColor := RGB(0, 0, 255);
      lb.lbHatch := 0;
      DeleteObject(SelectObject(mc.Handle,
        ExtCreatePen(PS_GEOMETRIC or PS_SOLID, 4, lb, 0, nil)));
      MoveToEx(mc.Handle, 10, 80, nil);
      LineTo(mc.Handle, 90, 80);
    finally
      mc.Free;
    end;
    bytes := MetaFileBytes(mf);
    Check(length(EmfRecords(bytes, R_CREATEBRUSHINDIRECT)) > 0,
      'recorded as EMR_CREATEBRUSHINDIRECT');
    CheckEqual(length(EmfRecords(bytes, R_EXTCREATEPEN)), 1,
      'recorded as EMR_EXTCREATEPEN');
    txt := RenderedEmf(mf);
  finally
    mf.Free;
  end;
  Check(PosEx(#10'1 0 0 rg'#10, txt) > 0, 'the brush colour');
  Check(PosEx(#10'0 0 1 RG'#10, txt) > 0, 'the extended pen colour');
end;

// the paths of the content that are painted, one item per path: its
// construction lines (m, l, c, re); a path ended by n (a clip) is dropped
function PaintedPaths(const Txt: RawUtf8): TRawUtf8DynArray;
var
  lines: TRawUtf8DynArray;
  path, op: RawUtf8;
  i, j, n: PtrInt;
begin
  result := nil;
  lines := nil;
  CsvToRawUtf8DynArray(pointer(Txt), lines, #10);
  path := '';
  for i := 0 to high(lines) do
  begin
    j := length(lines[i]);
    while (j > 0) and
          (lines[i][j] <> ' ') do
      dec(j);
    op := copy(lines[i], j + 1, maxInt);
    if (op = 'm') or (op = 'l') or (op = 'c') or (op = 're') then
      path := path + lines[i] + #10
    else if op = 'n' then
      path := ''
    else if (op = 'f') or (op = 'f*') or (op = 'S') or (op = 's') or
            (op = 'B') or (op = 'B*') or (op = 'b') or (op = 'b*') then
    begin
      if path <> '' then
      begin
        n := length(result);
        SetLength(result, n + 1);
        result[n] := path;
      end;
      path := '';
    end;
  end;
end;

// the box around the points of a path of PaintedPaths
function PathBox(const Path: RawUtf8): TPdfBox;
var
  lines, v: TRawUtf8DynArray;
  num: TDoubleDynArray;
  x1, y1, x2, y2: double;
  i, j, n: PtrInt;
  first: boolean;
begin
  lines := nil;
  CsvToRawUtf8DynArray(pointer(Path), lines, #10);
  first := true;
  x1 := 0;
  y1 := 0;
  x2 := 0;
  y2 := 0;
  for i := 0 to high(lines) do
  begin
    v := nil;
    CsvToRawUtf8DynArray(pointer(lines[i]), v, ' ');
    n := length(v) - 1; // the numbers, without the operator
    SetLength(num, n);
    for j := 0 to n - 1 do
      num[j] := GetExtended(pointer(v[j]));
    if v[n] = 're' then
    begin
      // x y w h: the second corner
      num[2] := num[0] + num[2];
      num[3] := num[1] + num[3];
    end;
    j := 0;
    while j + 1 < n do
    begin
      if first or (num[j] < x1) then
        x1 := num[j];
      if first or (num[j] > x2) then
        x2 := num[j];
      if first or (num[j + 1] < y1) then
        y1 := num[j + 1];
      if first or (num[j + 1] > y2) then
        y2 := num[j + 1];
      first := false;
      inc(j, 2);
    end;
  end;
  result := PdfBox(x1, y1, x2 - x1, y2 - y1);
end;

procedure TTestUiPdf.EmfMirroredBoxes;

  // the painted paths of a polygon and of four shapes on its corners,
  // recorded at K logical units per pixel, VX and VY < 0 mirroring an axis
  function Shapes(K, VX, VY: integer): TRawUtf8DynArray;
  var
    mf: TMetaFile;
    mc: TMetaFileCanvas;
    r: TRect;
    pts: array[0..3] of TPoint;
    i: integer;
  begin
    mf := TMetaFile.Create;
    try
      mf.Width := 100;
      mf.Height := 100;
      mc := TMetaFileCanvas.Create(mf, 0);
      try
        if K > 1 then
        begin
          SetMapMode(mc.Handle, MM_ANISOTROPIC);
          SetWindowExtEx(mc.Handle, 100 * K, 100 * K, nil);
          SetViewportExtEx(mc.Handle, VX, VY, nil);
          SetViewportOrgEx(mc.Handle, 60 * ord(VX < 0), 60 * ord(VY < 0), nil);
        end;
        // the reference: GDI records the points of a polygon as they are
        for i := 0 to 3 do
        begin
          pts[i].X := (10 + 40 * ord(i in [1, 2])) * K;
          pts[i].Y := (10 + 40 * ord(i >= 2)) * K;
        end;
        Polygon(mc.Handle, pts, 4);
        Rectangle(mc.Handle, 10 * K, 10 * K, 50 * K, 50 * K);
        Ellipse(mc.Handle, 10 * K, 10 * K, 50 * K, 50 * K);
        RoundRect(mc.Handle, 10 * K, 10 * K, 50 * K, 50 * K, 16 * K, 16 * K);
        r.Left := 10 * K;
        r.Top := 10 * K;
        r.Right := 50 * K;
        r.Bottom := 50 * K;
        FillRect(mc.Handle, r, GetStockObject(BLACK_BRUSH));
      finally
        mc.Free;
      end;
      result := PaintedPaths(RenderedEmf(mf));
    finally
      mf.Free;
    end;
  end;

  function SameBox(const A, B: TPdfBox): boolean;
  begin
    result := (Abs(A.Left - B.Left) < 0.02) and
              (Abs(A.Top - B.Top) < 0.02) and
              (Abs(A.Width - B.Width) < 0.02) and
              (Abs(A.Height - B.Height) < 0.02);
  end;

  // the polygon of Paths on the device pixels of the unmirrored one, and
  // each shape on it
  procedure SameAsPolygon(const Paths: TRawUtf8DynArray; const Ref: TPdfBox;
    const Msg: string);
  var
    i: integer;
  begin
    if CheckFailed(length(Paths) = 5, Msg) then
      exit;
    Check(SameBox(PathBox(Paths[0]), Ref), Msg);
    for i := 1 to 4 do
      Check(SameBox(PathBox(Paths[i]), Ref), Msg);
  end;

var
  px: TRawUtf8DynArray;
begin
  { with an axis mirrored, GDI records the box of Rectangle, Ellipse and
    RoundRect(100, 100, 500, 500) as 500,100,110,490 at 10 units per pixel:
    the recorded Right is the smaller value. BoxInclI and RoundRectI
    normalized first and added the device pixel on the other side, so the
    shape moved by one pixel; the corners of RoundRectI took the sign of the
    mapping }
  px := Shapes(1, 100, 100);
  if CheckFailed(length(px) = 5, 'the shapes') then
    exit;
  // mirrored at the origin 60: the polygons cover the same device pixels
  SameAsPolygon(px, PathBox(px[0]), 'on the polygon');
  SameAsPolygon(Shapes(10, -100, 100), PathBox(px[0]), 'mirrored in X');
  SameAsPolygon(Shapes(10, -100, -100), PathBox(px[0]), 'mirrored in X and Y');
end;

// the position of the last Op before Marker in the content, 0 if none
function PosBefore(const Txt, Marker, Op: RawUtf8): PtrInt;
var
  p, j: PtrInt;
begin
  result := 0;
  p := PosEx(Marker, Txt);
  j := PosEx(Op, Txt);
  while (j <> 0) and
        (j < p) do
  begin
    result := j;
    j := PosEx(Op, Txt, j + 1);
  end;
end;

// the number of q not closed by a Q before Marker in the content
function OpenBefore(const Txt, Marker: RawUtf8): integer;
var
  s: RawUtf8;
begin
  s := copy(Txt, 1, PosEx(Marker, Txt));
  result := CountOccurrences('q'#10, s) - CountOccurrences('Q'#10, s);
end;

// no q, Q or other graphics state operator within a path, no l, c or
// painting operator without a path
function ValidPaths(const Txt: RawUtf8): boolean;
var
  p: PUtf8Char;
  line, op: RawUtf8;
  i: PtrInt;
  inpath: boolean;
begin
  result := false;
  inpath := false;
  p := pointer(Txt);
  while p <> nil do
  begin
    line := GetNextLine(p, p);
    i := length(line);
    while (i > 0) and
          (line[i] <> ' ') do
      dec(i);
    op := copy(line, i + 1, length(line)); // case matters: M is the miter limit
    if (op = 'm') or
       (op = 're') then
      inpath := true
    else if (op = 'l') or
            (op = 'c') then
    begin
      if not inpath then
        exit;
    end
    else if (line = 'q') or
            (line = 'Q') or
            (op = 'w') or
            (op = 'd') or
            (op = 'J') or
            (op = 'j') or
            (op = 'M') or
            (op = 'RG') or
            (op = 'rg') or
            (op = 'gs') or
            (op = 'cm') or
            (op = 'BMC') or
            (op = 'BDC') or
            (op = 'EMC') then
    begin
      if inpath then
        exit;
    end
    else if (line = 'S') or
            (line = 'f') or
            (line = 'f*') or
            (line = 'B') or
            (line = 'B*') then
    begin
      if not inpath then
        exit;
      inpath := false;
    end
    else if line = 'n' then
      inpath := false;
  end;
  result := true;
end;

procedure TTestUiPdf.EmfClipRestoreDC;
var
  mf, mf2: TMetaFile;
  mc: TMetaFileCanvas;
  pen: HPEN;
  bmp: TBitmap;
  pts: array[0..2] of TPoint;
  doc: TPdfDocumentGdi;
  txt, meta, two, more, fill: RawUtf8;
  i: PtrInt;

  procedure Text(Y: integer; const Value: WideString);
  begin
    TextOutW(mc.Handle, 10, Y, pointer(Value), length(Value));
  end;

  procedure Clip(L, T, R, B: integer);
  var
    rgn: HRGN;
  begin
    rgn := CreateRectRgn(L, T, R, B);
    SelectClipRgn(mc.Handle, rgn); // EMR_EXTSELECTCLIPRGN, RGN_COPY
    DeleteObject(rgn);
  end;

  procedure TextState; // Q restores the font and the spacing too
  var
    pdf: TPdfDocument;
    page: TPdfPage;
    arial: TPdfFont;
    s: RawUtf8;
    k: integer;
  begin
    pdf := TPdfDocument.Create(false, 1251);
    try
      pdf.AddPage;
      page := pdf.Canvas.Page;
      arial := pdf.Canvas.SetFont('Arial', 10, []);
      pdf.Canvas.GSave;
      pdf.Canvas.SetFont('Arial', 20, [pfsBold]);
      pdf.Canvas.SetCharSpace(1);
      pdf.Canvas.SetWordSpace(2);
      pdf.Canvas.SetHorizontalScaling(90);
      pdf.Canvas.SetLeading(30);
      pdf.Canvas.GRestore;
      Check((page.Font = arial) and
            (page.FontSize = 10) and
            (page.CharSpace = 0) and
            (page.WordSpace = 0) and
            (page.HorizontalScaling = 0) and
            (page.Leading = 0), 'GRestore');
      for k := 1 to 2 do // two Cyrillic letters, clipped
        pdf.Canvas.TextRect(PdfRect(20, 700, 120, 680), BinaryOf([$c6, $e8]),
          paLeftJustify, true);
      s := pdf.Canvas.Contents.Writer.ToPdfString;
    finally
      pdf.Free;
    end;
    CheckEqual(CountOccurrences(' Tf'#10'<', s), 2, 'the Unicode font of each');
  end;

begin
  { EMR_RESTOREDC kept the clip of EMR_EXTSELECTCLIPRGN: the inner one stayed
    and its q was left open; the Q of a new clip kept the pen of before }
  mf := TMetaFile.Create;
  try
    mf.Width := 400;
    mf.Height := 400;
    mc := TMetaFileCanvas.Create(mf, 0);
    try
      SaveDC(mc.Handle);
      Clip(150, 150, 200, 200);
      Text(160, 'Saved');
      RestoreDC(mc.Handle, -1); // no clip: its q closed
      Clip(10, 10, 300, 300);
      Text(20, 'Outer');
      SaveDC(mc.Handle);
      Clip(50, 50, 100, 100);
      Text(60, 'Inner');
      RestoreDC(mc.Handle, -1); // the outer clip again
      Text(120, 'Back');
      pen := CreatePen(PS_DASH, 3, RGB(255, 0, 0));
      SelectObject(mc.Handle, pen);
      MoveToEx(mc.Handle, 20, 200, nil);
      LineTo(mc.Handle, 200, 200);
      Clip(20, 20, 350, 350); // Q q: the pen set again
      LineTo(mc.Handle, 200, 300);
      Text(310, 'Pen');
      SelectObject(mc.Handle, GetStockObject(BLACK_PEN));
      DeleteObject(pen);
    finally
      mc.Free;
    end;
    txt := RenderedEmf(mf, 0, 0, tcNeverClip);
  finally
    mf.Free;
  end;
  mf := TMetaFile.Create;
  try
    mf.Width := 400;
    mf.Height := 400;
    mc := TMetaFileCanvas.Create(mf, 0);
    try
      SaveDC(mc.Handle);
      Clip(10, 10, 100, 100);
      SetMetaRgn(mc.Handle); // the clip stays, part of the meta region
      Clip(0, 0, 300, 300);
      Text(20, 'Meta');
      RestoreDC(mc.Handle, -1); // before the meta region
      Text(150, 'Free');
      // a clip change within a path applies once the path is painted
      SaveDC(mc.Handle);
      Clip(10, 10, 300, 300);
      BeginPath(mc.Handle);
      MoveToEx(mc.Handle, 20, 200, nil);
      LineTo(mc.Handle, 200, 200);
      RestoreDC(mc.Handle, -1);
      EndPath(mc.Handle);
      StrokePath(mc.Handle);
      SaveDC(mc.Handle);
      Clip(10, 10, 300, 300);
      BeginPath(mc.Handle);
      MoveToEx(mc.Handle, 20, 210, nil);
      LineTo(mc.Handle, 200, 210);
      EndPath(mc.Handle);
      RestoreDC(mc.Handle, -1);
      StrokePath(mc.Handle);
      BeginPath(mc.Handle);
      MoveToEx(mc.Handle, 20, 220, nil);
      LineTo(mc.Handle, 200, 220);
      SaveDC(mc.Handle);
      Clip(10, 10, 300, 300);
      RestoreDC(mc.Handle, -1);
      LineTo(mc.Handle, 200, 230);
      EndPath(mc.Handle);
      StrokePath(mc.Handle);
      Text(250, 'Path');
      BeginPath(mc.Handle); // SelectClipPath consumes the path
      MoveToEx(mc.Handle, 20, 260, nil);
      LineTo(mc.Handle, 200, 260);
      MoveToEx(mc.Handle, 20, 265, nil);
      EndPath(mc.Handle);
      SelectClipPath(mc.Handle, RGN_COPY);
      LineTo(mc.Handle, 200, 265); // after the path: a line of its own
      Clip(0, 0, 350, 350);
      Text(270, 'After');
      BeginPath(mc.Handle); // painted under the clip of StrokePath, as GDI
      MoveToEx(mc.Handle, 20, 290, nil);
      LineTo(mc.Handle, 200, 290);
      Clip(0, 0, 30, 350);
      EndPath(mc.Handle);
      StrokePath(mc.Handle);
    finally
      mc.Free;
    end;
    meta := RenderedEmf(mf, 0, 0, tcNeverClip);
  finally
    mf.Free;
  end;
  // what is drawn in a path bracket but is no geometry goes to the page
  mf := TMetaFile.Create;
  bmp := TBitmap.Create;
  try
    mf.Width := 400;
    mf.Height := 400;
    bmp.PixelFormat := pf24bit;
    bmp.Width := 4;
    bmp.Height := 4;
    mc := TMetaFileCanvas.Create(mf, 0);
    try
      BeginPath(mc.Handle);
      Text(20, 'InPath');
      mc.Draw(10, 40, bmp);
      MoveToEx(mc.Handle, 20, 80, nil);
      LineTo(mc.Handle, 200, 80);
      SelectObject(mc.Handle, GetStockObject(BLACK_PEN)); // a pen of the bracket
      LineTo(mc.Handle, 200, 120);
      EndPath(mc.Handle);
      StrokePath(mc.Handle);
      BeginPath(mc.Handle); // a shape adds to the path, painted once
      Rectangle(mc.Handle, 250, 250, 300, 300);
      EndPath(mc.Handle);
      SelectObject(mc.Handle, GetStockObject(NULL_PEN));
      SelectObject(mc.Handle, GetStockObject(GRAY_BRUSH)); // as FPC selects none
      MoveToEx(mc.Handle, 20, 350, nil);
      LineTo(mc.Handle, 200, 350); // of a null pen: ended, not in the fill
      FillPath(mc.Handle);
    finally
      mc.Free;
    end;
    more := RenderedEmf(mf, 0, 0, tcNeverClip);
  finally
    bmp.Free;
    mf.Free;
  end;
  // the painting records as GDI paints: fill mode, closed figures
  mf := TMetaFile.Create;
  try
    mf.Width := 400;
    mf.Height := 400;
    mc := TMetaFileCanvas.Create(mf, 0);
    try
      SetPolyFillMode(mc.Handle, ALTERNATE);
      SelectObject(mc.Handle, GetStockObject(NULL_PEN));
      SelectObject(mc.Handle, GetStockObject(NULL_BRUSH));
      pts[0].X := 20;
      pts[0].Y := 20;
      pts[1].X := 100;
      pts[1].Y := 20;
      pts[2].X := 60;
      pts[2].Y := 90;
      BeginPath(mc.Handle); // kept although neither pen nor brush shows it
      Polygon(mc.Handle, pts, 3);
      EndPath(mc.Handle);
      SelectObject(mc.Handle, GetStockObject(GRAY_BRUSH));
      FillPath(mc.Handle); // f* for ALTERNATE
      SelectObject(mc.Handle, GetStockObject(BLACK_PEN));
      BeginPath(mc.Handle); // an open triangle, closed by StrokeAndFillPath
      MoveToEx(mc.Handle, 20, 200, nil);
      LineTo(mc.Handle, 100, 200);
      LineTo(mc.Handle, 60, 290);
      Rectangle(mc.Handle, 150, 200, 200, 250); // a figure of its own
      EndPath(mc.Handle);
      StrokeAndFillPath(mc.Handle);
    finally
      mc.Free;
    end;
    fill := RenderedEmf(mf, 0, 0, tcNeverClip);
  finally
    mf.Free;
  end;
  // a metafile ending in a path never painted, then another one
  mf := TMetaFile.Create;
  mf2 := TMetaFile.Create;
  doc := TPdfDocumentGdi.Create;
  try
    mf.Width := 400;
    mf.Height := 400;
    mc := TMetaFileCanvas.Create(mf, 0);
    try
      BeginPath(mc.Handle);
      MoveToEx(mc.Handle, 20, 20, nil);
      LineTo(mc.Handle, 200, 20);
      EndPath(mc.Handle);
    finally
      mc.Free;
    end;
    mf2.Width := 400;
    mf2.Height := 400;
    mc := TMetaFileCanvas.Create(mf2, 0);
    try
      MoveToEx(mc.Handle, 20, 40, nil);
      LineTo(mc.Handle, 200, 40);
    finally
      mc.Free;
    end;
    doc.Info.CreationDate := FIXED_DATE;
    doc.CompressionMethod := cmNone;
    doc.EmbeddedTTF := false;
    doc.StandardFontsReplace := true;
    doc.AddPage;
    RenderMetaFile(doc.Canvas, mf);
    RenderMetaFile(doc.Canvas, mf2);
    two := SavedPdf(doc);
  finally
    doc.Free;
    mf2.Free;
    mf.Free;
  end;
  CheckEqual(CountOccurrences('q'#10, txt), CountOccurrences('Q'#10, txt),
    'q and Q balanced');
  Check(OperandsBefore(txt, '(Inner)', ' re') <>
    OperandsBefore(txt, '(Outer)', ' re'), 'the inner clip');
  CheckEqual(OperandsBefore(txt, '(Back)', ' re'),
    OperandsBefore(txt, '(Outer)', ' re'), 'the outer clip restored');
  Check(PosBefore(txt, '(Pen)', ' RG'#10) > PosBefore(txt, '(Pen)', #10'Q'#10),
    'the pen colour after Q');
  Check(PosBefore(txt, '(Pen)', ' w'#10) > PosBefore(txt, '(Pen)', #10'Q'#10),
    'the pen width after Q');
  Check(PosBefore(txt, '(Pen)', ' d'#10) > PosBefore(txt, '(Pen)', #10'Q'#10),
    'the pen dash after Q');
  Check(PosBefore(txt, '(Pen)', ' Tf'#10) > PosBefore(txt, '(Pen)', #10'Q'#10),
    'the font after Q');
  CheckEqual(CountOccurrences('q'#10, meta), CountOccurrences('Q'#10, meta),
    'q and Q balanced with SetMetaRgn');
  CheckEqual(OpenBefore(meta, '(Meta)'), 3, 'the meta region kept');
  CheckEqual(OpenBefore(meta, '(Free)'), 1, 'the meta region restored');
  Check(ValidPaths(meta), 'valid paths');
  CheckEqual(CountOccurrences(' l'#10, meta), 6, 'every segment kept');
  Check((PosEx('0 842 22.5 -262.5 re', meta) > 0) and
        (PosEx('0 842 22.5 -262.5 re', meta) < PosEx('15 624.5 m', meta)),
    'the path under the clip of its painting');
  Check(PosEx('(InPath)', more) > 0, 'text in a path');
  Check(PosEx(' Do'#10, more) > 0, 'a bitmap in a path');
  Check(ValidPaths(more), 'valid paths with text and bitmap');
  CheckEqual(CountOccurrences('S'#10, more), 1, 'the path stroked once');
  CheckEqual(CountOccurrences(#10'B'#10, more) + CountOccurrences(#10'f'#10, more) +
    CountOccurrences(#10'B*'#10, more) + CountOccurrences(#10'f*'#10, more), 1,
    'the shape painted once');
  Check(PosEx('75 827 l'#10, fill) > 0, 'a polygon of no pen nor brush kept');
  CheckEqual(CountOccurrences(#10'f*'#10, fill), 1, 'FillPath in ALTERNATE mode');
  i := PosEx(' re'#10, fill);
  while (i > 1) and
        (fill[i - 1] <> #10) do
    dec(i);
  Check((i > 2) and
        (copy(fill, i - 2, 2) = 'h'#10), 'StrokeAndFillPath closes the figure');
  Check(PosBefore(meta, '(After)', ' re'#10) > PosBefore(meta, '(After)', ' l'#10),
    'a clip after SelectClipPath');
  Check(PosEx(' l'#10'S'#10, two) > 0, 'a line after a path never painted');
  TextState;
end;

procedure TTestUiPdf.EmfUnderlineClipped;
var
  mf: TMetaFile;
  mc: TMetaFileCanvas;
  font: HFONT;
  pen: HPEN;
  r: TRect;
  s: WideString;
  txt: RawUtf8;
begin
  { the Q after a clipped text forgot only the fill colour, while its
    underline had set the pen and then the one of before again: a line of
    that pen kept the width of before the q }
  mf := TMetaFile.Create;
  try
    mf.Width := 400;
    mf.Height := 400;
    mc := TMetaFileCanvas.Create(mf, 0);
    try
      pen := CreatePen(PS_SOLID, 1, 0); // of a width: NeedPen caches it
      SelectObject(mc.Handle, pen);
      font := CreateFontW(-20, 0, 0, 0, FW_NORMAL, 0, 1, 0, DEFAULT_CHARSET,
        0, 0, 0, 0, 'Arial');
      SelectObject(mc.Handle, font);
      SetTextColor(mc.Handle, RGB(255, 0, 0));
      r.Left := 10; // not Rect(): a type of the windows unit on FPC
      r.Top := 10;
      r.Right := 300;
      r.Bottom := 60;
      s := 'Under';
      ExtTextOutW(mc.Handle, 10, 10, ETO_CLIPPED, @r, pointer(s), length(s), nil);
      MoveToEx(mc.Handle, 20, 200, nil); // the pen of before the text
      LineTo(mc.Handle, 200, 200);
      s := 'End';
      TextOutW(mc.Handle, 10, 300, pointer(s), length(s));
      SelectObject(mc.Handle, GetStockObject(SYSTEM_FONT));
      SelectObject(mc.Handle, GetStockObject(BLACK_PEN));
      DeleteObject(font);
      DeleteObject(pen);
    finally
      mc.Free;
    end;
    txt := RenderedEmf(mf);
  finally
    mf.Free;
  end;
  Check(PosEx('(Under)', txt) > 0, 'the text');
  Check(PosBefore(txt, '(End)', ' w'#10) > PosBefore(txt, '(End)', #10'Q'#10),
    'the pen width after the Q of the text');
end;

procedure TTestUiPdf.EmfNullPenLines;
var
  mf: TMetaFile;
  mc: TMetaFileCanvas;
  pen: HPEN;
  txt, two: RawUtf8;
begin
  { GDI draws no line of a null pen: its m l and the ArcTo stayed open, the
    next shape stroked them in the colour of before, and the Arc was
    stroked at once; a line of a pen is stroked at once, yet the next shape
    wrote a lone S }
  mf := TMetaFile.Create;
  try
    mf.Width := 400;
    mf.Height := 400;
    mc := TMetaFileCanvas.Create(mf, 0);
    try
      SelectObject(mc.Handle, GetStockObject(NULL_PEN));
      MoveToEx(mc.Handle, 20, 20, nil);
      LineTo(mc.Handle, 200, 20);
      ArcTo(mc.Handle, 20, 40, 120, 140, 120, 90, 20, 90);
      Arc(mc.Handle, 150, 40, 250, 140, 250, 90, 150, 90);
      SelectObject(mc.Handle, GetStockObject(GRAY_BRUSH));
      Rectangle(mc.Handle, 250, 250, 300, 300);
    finally
      mc.Free;
    end;
    txt := RenderedEmf(mf, 0, 0, tcNeverClip);
  finally
    mf.Free;
  end;
  mf := TMetaFile.Create;
  try
    mf.Width := 400;
    mf.Height := 400;
    mc := TMetaFileCanvas.Create(mf, 0);
    try
      pen := CreatePen(PS_SOLID, 1, 0);
      SelectObject(mc.Handle, pen);
      MoveToEx(mc.Handle, 20, 20, nil);
      LineTo(mc.Handle, 200, 20);
      SelectObject(mc.Handle, GetStockObject(GRAY_BRUSH));
      Rectangle(mc.Handle, 250, 250, 300, 300);
      SelectObject(mc.Handle, GetStockObject(BLACK_PEN));
      DeleteObject(pen);
    finally
      mc.Free;
    end;
    two := RenderedEmf(mf, 0, 0, tcNeverClip);
  finally
    mf.Free;
  end;
  CheckEqual(CountOccurrences(#10'S'#10, txt), 0, 'a null pen strokes nothing');
  Check(ValidPaths(txt), 'valid paths of a null pen');
  Check((PosBefore(txt, #10'f'#10, ' l'#10) > 0) and
        (PosBefore(txt, #10'f'#10, ' l'#10) < PosBefore(txt, #10'f'#10, #10'n'#10)),
    'the line ended before the shape');
  Check((PosBefore(txt, #10'f'#10, ' c'#10) > 0) and
        (PosBefore(txt, #10'f'#10, ' c'#10) < PosBefore(txt, #10'f'#10, #10'n'#10)),
    'the arcs ended before the shape');
  CheckEqual(CountOccurrences(#10'S'#10, two), 1, 'the line stroked once');
  Check(ValidPaths(two), 'no stroke left pending for the shape');
end;

// the content of a metafile of the lines of LineAfterEndedPath, case Kind
function LineAfterEndedPathEmf(Kind: integer): RawUtf8;
var
  mf: TMetaFile;
  mc: TMetaFileCanvas;
  pen: HPEN;
  rgn: HRGN;
  pts: array[0..3] of TPoint;
  counts: array[0..1] of DWORD;
begin
  pts[0].X := 20;
  pts[0].Y := 200;
  pts[1].X := 90;
  pts[1].Y := 250;
  pts[2].X := 150;
  pts[2].Y := 200;
  pts[3].X := 220;
  pts[3].Y := 250;
  counts[0] := 2;
  counts[1] := 2;
  mf := TMetaFile.Create;
  try
    mf.Width := 400;
    mf.Height := 400;
    mc := TMetaFileCanvas.Create(mf, 0);
    try
      pen := CreatePen(PS_SOLID, 1, 0);
      SelectObject(mc.Handle, pen);
      case Kind of
        0, 1: // PolylineTo alone, of a pen or of a null pen
          begin
            if Kind = 1 then
              SelectObject(mc.Handle, GetStockObject(NULL_PEN));
            MoveToEx(mc.Handle, 20, 60, nil);
            PolylineTo(mc.Handle, PPoint(@pts)^, 2);
          end;
        2: // a polyline of a null pen ends with n
          begin
            SelectObject(mc.Handle, GetStockObject(GRAY_BRUSH)); // else left out
            SelectObject(mc.Handle, GetStockObject(NULL_PEN));
            Polyline(mc.Handle, PPoint(@pts)^, 2);
            SelectObject(mc.Handle, pen);
          end;
        3: // FillRgn
          begin
            rgn := CreateRectRgn(250, 250, 300, 300);
            FillRgn(mc.Handle, rgn, GetStockObject(GRAY_BRUSH));
            DeleteObject(rgn);
          end;
        4: // PolyPolyline
          PolyPolyline(mc.Handle, PPoint(@pts)^, PDWORD(@counts)^, 2);
        5: // PolylineTo within a path, painted by StrokePath
          begin
            BeginPath(mc.Handle);
            MoveToEx(mc.Handle, 20, 60, nil);
            PolylineTo(mc.Handle, PPoint(@pts)^, 2);
            EndPath(mc.Handle);
            StrokePath(mc.Handle);
          end;
      end;
      if Kind in [2..4] then
      begin
        MoveToEx(mc.Handle, 20, 100, nil); // the line after it, nothing else
        LineTo(mc.Handle, 300, 100);
      end;
      SelectObject(mc.Handle, GetStockObject(BLACK_PEN));
      DeleteObject(pen);
    finally
      mc.Free;
    end;
    result := RenderedEmf(mf, 0, 0, tcNeverClip);
  finally
    mf.Free;
  end;
end;

procedure TTestUiPdf.EmfLineAfterEndedPath;
const
  STROKES: array[0..5] of integer = (1, 0, 1, 1, 2, 1);
  LINES: array[0..5] of integer = (2, 2, 2, 1, 3, 2);
  WHAT: array[0..5] of RawUtf8 = ('PolylineTo', 'PolylineTo of a null pen',
    'a line after a null pen polyline', 'a line after FillRgn',
    'a line after PolyPolyline', 'PolylineTo in a path');
var
  k: integer;
  txt: RawUtf8;
begin
  { TPdfCanvas.NewPath set the flag that tells the renderer a GDI path is
    being recorded: after a record that ended its path with n, a line had
    no S, and without a MoveTo no m, and PolylineTo wrote its own n first
    and was never stroked }
  for k := 0 to high(STROKES) do
  begin
    txt := LineAfterEndedPathEmf(k);
    CheckEqual(CountOccurrences(#10'S'#10, txt), STROKES[k], WHAT[k]);
    CheckEqual(CountOccurrences(' l'#10, txt), LINES[k], WHAT[k]);
    CheckUtf8(ValidPaths(txt), WHAT[k]);
    CheckUtf8(PosBefore(txt, 'endstream', ' l'#10) <
      MaxPtrInt(PosBefore(txt, 'endstream', #10'S'#10),
        PosBefore(txt, 'endstream', #10'n'#10)), WHAT[k]); // no path left open
  end;
end;

// not in FPC's windows unit
function GdiAbortPath(DC: HDC): BOOL; stdcall;
  external 'gdi32.dll' name 'AbortPath';

function Between(P, After, Before: PtrInt): boolean;
begin
  result := (P > After) and
            (P < Before);
end;

// the operand Item of the line Index lines before the first Op line of Txt
function OperandAt(const Txt, Op: RawUtf8; Index, Item: integer): double;
var
  p, i: PtrInt;
  line: RawUtf8;
begin
  p := PosEx(Op, Txt);
  for i := 0 to Index do
  begin
    while (p > 1) and
          (Txt[p - 1] <> #10) do
      dec(p);
    dec(p); // the #10 before the line
  end;
  line := copy(Txt, p + 1, PosEx(#10, Txt, p + 1) - p - 1);
  result := GetExtended(pointer(GetCsvItem(pointer(line), Item, ' ')));
end;

// the content of a metafile of text in a path, case Kind of EmfTextInPath
function TextInPathEmf(Kind: integer): RawUtf8;
var
  mf: TMetaFile;
  mc: TMetaFileCanvas;
  lf: TLogFontW;
  fnt, fnt2: HFONT;
  brush: HBRUSH;
  r: TRect;
  dc: HDC;
begin
  FillChar(lf, SizeOf(lf), 0);
  lf.lfHeight := -20;
  lf.lfUnderline := ord(Kind = 6);
  if Kind = 10 then
    lf.lfEscapement := 900;
  Utf8ToWideChar(@lf.lfFaceName, 'Arial');
  fnt := CreateFontIndirectW(lf);
  lf.lfUnderline := 0;
  Utf8ToWideChar(@lf.lfFaceName, 'Courier New');
  fnt2 := CreateFontIndirectW(lf);
  brush := CreateSolidBrush($0000FF); // red
  mf := TMetaFile.Create;
  try
    mf.Width := 400;
    mf.Height := 400;
    mc := TMetaFileCanvas.Create(mf, 0);
    try
      dc := mc.Handle;
      SelectObject(dc, fnt);
      SelectObject(dc, GetStockObject(BLACK_PEN));
      if Kind = 5 then
        SelectObject(dc, GetStockObject(NULL_BRUSH))
      else
        SelectObject(dc, brush);
      SetTextColor(dc, $FF0000); // blue
      if Kind in [7, 10] then
      begin
        SetBkMode(dc, OPAQUE);
        SetTextAlign(dc, TA_BASELINE);
      end
      else
        SetBkMode(dc, TRANSPARENT);
      BeginPath(dc);
      if Kind = 9 then
      begin
        MoveToEx(dc, 100, 100, nil);
        LineTo(dc, 150, 100);
      end;
      if Kind = 4 then
      begin
        r.Left := 0;
        r.Top := 0;
        r.Right := 300;
        r.Bottom := 100;
        ExtTextOutW(dc, 20, 20, ETO_CLIPPED, @r, 'Path', 4, nil);
      end
      else
        TextOutW(dc, 20, 20, 'Path', 4);
      if Kind = 9 then
        LineTo(dc, 150, 150);
      EndPath(dc);
      if Kind = 8 then
      begin
        SelectObject(dc, fnt2); // drawn at once, before the path
        TextOutW(dc, 20, 200, 'Page', 4);
      end;
      case Kind of
        1, 6:
          StrokePath(dc);
        2:
          StrokeAndFillPath(dc);
        3:
          GdiAbortPath(dc);
      else
        FillPath(dc);
      end;
      SelectObject(dc, GetStockObject(SYSTEM_FONT));
      SelectObject(dc, GetStockObject(WHITE_BRUSH));
    finally
      mc.Free;
    end;
    result := RenderedEmf(mf, 0, 0, tcNeverClip);
  finally
    mf.Free;
    DeleteObject(fnt);
    DeleteObject(fnt2);
    DeleteObject(brush);
  end;
end;

procedure TTestUiPdf.EmfTextInPath;
const
  MODES: array[0..10] of RawUtf8 = ('0 Tr', '1 Tr', '2 Tr', '', '', '', '1 Tr',
    '0 Tr', '0 Tr', '0 Tr', '0 Tr');
  TEXTS: array[0..10] of integer = (1, 1, 1, 0, 0, 0, 1, 1, 2, 1, 1);
  WHAT: array[0..10] of RawUtf8 = ('FillPath', 'StrokePath',
    'StrokeAndFillPath', 'AbortPath', 'ETO_CLIPPED', 'a null brush',
    'an underline', 'an opaque background', 'text after the path',
    'lines around the text', 'a turned opaque background');
var
  k: integer;
  txt: RawUtf8;
  tr, bt: PtrInt;
  base: double;
begin
  { GDI adds the outlines of text in a path to the path, painted or dropped
    with it, in the brush or the pen of the painting record: the renderer
    drew the text at once, in the text colour }
  for k := 0 to high(MODES) do
  begin
    txt := TextInPathEmf(k);
    CheckEqual(CountOccurrences(#10'BT'#10, txt), TEXTS[k], WHAT[k]);
    if MODES[k] <> '' then
      CheckUtf8(PosEx(#10 + MODES[k] + #10, txt) > 0, WHAT[k])
    else
      CheckUtf8(PosEx(' Tr'#10, txt) = 0, WHAT[k]);
    CheckUtf8(ValidPaths(txt), WHAT[k]);
    CheckEqual(OpenBefore(txt, 'endstream'), 0, WHAT[k]);
    // the text colour only for the text drawn at once
    CheckUtf8((PosEx(#10'0 0 1 rg'#10, txt) > 0) = (k = 8), WHAT[k]);
    CheckUtf8(PosEx(#10'0 Tz'#10, txt) = 0, WHAT[k]); // no text scaled to nothing
    case k of
      6:
        begin
          CheckEqual(CountOccurrences(#10'S'#10, txt), 1, 'no stroke of its own');
          CheckEqual(CountOccurrences(#10'h'#10, txt), 1, 'the underline closed');
        end;
      7:
        begin
          CheckEqual(CountOccurrences(#10'h'#10, txt), 1,
            'the background as a figure');
          // the cell around the baseline of TA_BASELINE, Y up in PDF
          base := OperandAt(txt, ' Td'#10, 0, 1);
          Check((OperandAt(txt, #10'h'#10, 2, 1) > base) and // its top
                (OperandAt(txt, #10'h'#10, 1, 1) < base),
            'the background around the baseline');
        end;
      8:
        begin
          tr := PosEx(' Tr'#10, txt);
          bt := PosEx(#10'BT'#10, txt, tr);
          Check((tr > 0) and
                (PosEx(' Tf'#10, txt, tr) > 0) and
                (PosEx(' Tf'#10, txt, tr) < bt),
            'the text of the path selects its own font');
          Check(Between(PosEx('Tc'#10, txt, tr), tr, bt) and
                Between(PosEx('Tw'#10, txt, tr), tr, bt) and
                Between(PosEx(' Tz'#10, txt, tr), tr, bt),
            'and its own spacing');
        end;
      9:
        CheckEqual(CountOccurrences(' m'#10, txt), 3,
          'the line after the text starts a figure');
      10: // turned by 90 degrees: its top and bottom apart in X, not in Y
        Check((abs(OperandAt(txt, #10'h'#10, 2, 1) -
                   OperandAt(txt, #10'h'#10, 1, 1)) < 0.01) and
              (abs(OperandAt(txt, #10'h'#10, 2, 0) -
                   OperandAt(txt, #10'h'#10, 1, 0)) > 5),
          'the background turned with the text');
    end;
  end;
end;


{$ifndef NO_USE_PDFSECURITY}
type
  // to read the protected file key of TPdfEncryptionAes256
  TAesAccess = class(TPdfEncryptionAes256);
{$endif NO_USE_PDFSECURITY}

// two boxes the same within the rounding of the content stream
function SameBox(const A, B: TPdfBox): boolean;
begin
  result := (Abs(A.Left - B.Left) < 0.02) and
            (Abs(A.Top - B.Top) < 0.02) and
            (Abs(A.Width - B.Width) < 0.02) and
            (Abs(A.Height - B.Height) < 0.02);
end;

// text in the stock font Stock after a large Arial, or (Reference) in a font
// created from the LOGFONT of that stock font; Mapped device pixels per
// logical unit, 1 for MM_TEXT; AsStock: selected by its stock index, as some
// Windows builds record DEFAULT_GUI_FONT and others as a font of the metafile
function StockFontEmf(Stock: integer; Reference: boolean;
  Mapped: integer; AsStock: boolean = false): RawUtf8;
var
  mf: TMetaFile;
  mc: TMetaFileCanvas;
  lf: TLogFontW;
  f, g: HFONT;
  bytes: RawByteString;
  fonts, sel: TIntegerDynArray;
  i, j: PtrInt;
begin
  FillChar(lf, SizeOf(lf), 0);
  lf.lfHeight := -40;
  Utf8ToWideChar(@lf.lfFaceName, 'Arial');
  f := CreateFontIndirectW(lf);
  GetObjectW(GetStockObject(Stock), SizeOf(lf), @lf);
  g := CreateFontIndirectW(lf);
  mf := TMetaFile.Create;
  try
    mf.Width := 400;
    mf.Height := 400;
    mc := TMetaFileCanvas.Create(mf, 0);
    try
      if Mapped > 1 then
      begin
        SetMapMode(mc.Handle, MM_ANISOTROPIC);
        SetWindowExtEx(mc.Handle, 100, 100, nil);
        SetViewportExtEx(mc.Handle, 100 * Mapped, 100 * Mapped, nil);
      end;
      SelectObject(mc.Handle, f);
      TextOutW(mc.Handle, 10, 10, 'Arial', 5);
      if Reference then
        SelectObject(mc.Handle, g)
      else
        SelectObject(mc.Handle, GetStockObject(Stock));
      TextOutW(mc.Handle, 10, 100, 'Stock', 5);
      SelectObject(mc.Handle, GetStockObject(SYSTEM_FONT));
    finally
      mc.Free;
    end;
    if AsStock then
    begin
      // a font of the metafile of the stock font's face: selected by index
      bytes := MetaFileBytes(mf);
      fonts := EmfRecords(bytes, R_EXTCREATEFONTINDIRECTW);
      sel := EmfRecords(bytes, R_SELECTOBJECT);
      for i := 0 to high(fonts) do
        if CompareMem(@PByteArray(bytes)[fonts[i] + 40], @lf.lfFaceName,
             SizeOf(lf.lfFaceName)) then
          for j := 0 to high(sel) do
            if PCardinal(@PByteArray(bytes)[sel[j] + 8])^ =
               PCardinal(@PByteArray(bytes)[fonts[i] + 8])^ then
              PCardinal(@PByteArray(bytes)[sel[j] + 8])^ :=
                $80000000 or cardinal(Stock);
      mf.Handle := SetEnhMetaFileBits(length(bytes), pointer(bytes));
    end;
    result := RenderedEmf(mf);
  finally
    mf.Free;
    DeleteObject(f);
    DeleteObject(g);
  end;
end;

// SYSTEM_FONT text on an opaque background at device pixel 320,320, aligned
// by Align, at Mapped device pixels per logical unit
function StockTextEmf(Mapped, Align: integer): RawUtf8;
var
  mf: TMetaFile;
  mc: TMetaFileCanvas;
  brush: HBRUSH;
  dc: HDC;
begin
  brush := CreateSolidBrush($0000FF);
  mf := TMetaFile.Create;
  try
    mf.Width := 400;
    mf.Height := 400;
    mc := TMetaFileCanvas.Create(mf, 0);
    try
      dc := mc.Handle;
      if Mapped > 1 then
      begin
        SetMapMode(dc, MM_ANISOTROPIC);
        SetWindowExtEx(dc, 100, 100, nil);
        SetViewportExtEx(dc, 100 * Mapped, 100 * Mapped, nil);
      end;
      SelectObject(dc, GetStockObject(SYSTEM_FONT));
      SelectObject(dc, brush); // the background drawn in the brush's colour
      SetBkMode(dc, OPAQUE);
      SetBkColor(dc, $0000FF);
      SetTextAlign(dc, Align);
      TextOutW(dc, 320 div Mapped, 320 div Mapped, 'Stock', 5);
      SelectObject(dc, GetStockObject(WHITE_BRUSH));
    finally
      mc.Free;
    end;
    result := RenderedEmf(mf);
  finally
    mf.Free;
    DeleteObject(brush);
  end;
end;

// text in a metafile that selects no font: the DC's own, SYSTEM_FONT; at two
// device pixels per logical unit, set after the start (Mapped), and after a
// selection of SYSTEM_FONT (Selected)
function DefaultFontEmf(Mapped: boolean = false;
  Selected: boolean = false): RawUtf8;
var
  mf: TMetaFile;
  dc: HDC;
begin
  dc := CreateEnhMetaFileW(0, nil, nil, nil);
  if Selected then
    SelectObject(dc, GetStockObject(SYSTEM_FONT));
  if Mapped then
  begin
    SetMapMode(dc, MM_ANISOTROPIC);
    SetWindowExtEx(dc, 100, 100, nil);
    SetViewportExtEx(dc, 200, 200, nil);
  end;
  TextOutW(dc, 10, 100, 'Stock', 5);
  mf := TMetaFile.Create;
  try
    mf.Handle := CloseEnhMetaFile(dc);
    result := RenderedEmf(mf);
  finally
    mf.Free;
  end;
end;

// the lines of Txt from the last Tf before Marker to Marker
function LastTextState(const Txt, Marker: RawUtf8): RawUtf8;
var
  m, p, q: PtrInt;
begin
  result := '';
  m := PosEx(Marker, Txt);
  p := 0;
  q := PosEx(' Tf'#10, Txt);
  while (q > 0) and
        (q < m) do
  begin
    p := q;
    q := PosEx(' Tf'#10, Txt, q + 1);
  end;
  if p = 0 then
    exit;
  while (p > 1) and
        (Txt[p - 1] <> #10) do
    dec(p);
  result := copy(Txt, p, m - p);
end;

// the size of the last Tf before Marker, 0 if none
function LastFontSize(const Txt, Marker: RawUtf8): double;
var
  state: RawUtf8;
begin
  state := LastTextState(Txt, Marker);
  result := GetExtended(pointer(GetCsvItem(pointer(state), 1, ' ')));
end;

// the /BaseFont names of Txt, in their order
function BaseFonts(const Txt: RawUtf8): RawUtf8;
var
  p, e: PtrInt;
begin
  result := '';
  p := PosEx('/BaseFont/', Txt);
  while p > 0 do
  begin
    e := p + 10;
    while (e <= length(Txt)) and
          not (Txt[e] in ['/', '>', ' ', #10]) do
      inc(e);
    result := result + copy(Txt, p + 10, e - p - 10) + ' ';
    p := PosEx('/BaseFont/', Txt, e);
  end;
end;

procedure TTestUiPdf.EmfStockFontMetrics;
const
  STOCK: array[0..2] of integer = (SYSTEM_FONT, DEFAULT_GUI_FONT,
    ANSI_FIXED_FONT);
  SCALES: array[0..1] of integer = (2, 32);
  ALIGNS: array[0..1] of integer = (TA_TOP, TA_BASELINE);
var
  i, m, a: integer;
  txt, ref, mapped: RawUtf8;
  paths, mpaths: TRawUtf8DynArray;
  b1, b2: TPdfBox;
begin
  { a stock font selected after a font of the metafile kept that font's
    LOGFONT and metrics: its text was drawn in the size, face and ascent
    of the font before; as GDI, it now takes the stock font's own, in
    device pixels under any map mode (DEFAULT_GUI_FONT is recorded as a
    font of the metafile) - and text before any selection had size 0 }
  for i := 0 to high(STOCK) do
  begin
    txt := StockFontEmf(STOCK[i], false, 1);
    ref := StockFontEmf(STOCK[i], true, 1);
    Check(LastTextState(ref, '(Stock) Tj') <> '', 'the reference drawn');
    CheckEqual(LastTextState(txt, '(Stock) Tj'),
      LastTextState(ref, '(Stock) Tj'),
      'the stock font''s own size and position');
    CheckEqual(BaseFonts(txt), BaseFonts(ref), 'the stock font''s own face');
    for m := 0 to high(SCALES) do
    begin
      mapped := StockFontEmf(STOCK[i], false, SCALES[m]);
      if STOCK[i] = DEFAULT_GUI_FONT then
      begin
        // a TrueType face: logical units, as a font of the metafile - and
        // so selected by its stock index
        Check(Abs(LastFontSize(mapped, '(Stock) Tj') -
                  SCALES[m] * LastFontSize(txt, '(Stock) Tj')) < 0.02,
          'a font of the metafile: of logical units');
        Check(Abs(LastFontSize(StockFontEmf(STOCK[i], false, SCALES[m], true),
          '(Stock) Tj') - SCALES[m] * LastFontSize(txt, '(Stock) Tj')) < 0.02,
          'by its stock index: of logical units');
      end
      else
        Check(Abs(LastFontSize(mapped, '(Stock) Tj') -
                  LastFontSize(txt, '(Stock) Tj')) < 0.02,
          'of device pixels under a map mode');
    end;
  end;
  // its position and background under a map mode: the rounded lfHeight was
  // 0 at 32 pixels per unit
  for a := 0 to high(ALIGNS) do
  begin
    txt := StockTextEmf(1, ALIGNS[a]);
    paths := PaintedPaths(txt);
    for m := 0 to high(SCALES) do
    begin
      mapped := StockTextEmf(SCALES[m], ALIGNS[a]);
      Check((Abs(OperandAt(mapped, '(Stock) Tj', 1, 0) -
                 OperandAt(txt, '(Stock) Tj', 1, 0)) < 0.05) and
            (Abs(OperandAt(mapped, '(Stock) Tj', 1, 1) -
                 OperandAt(txt, '(Stock) Tj', 1, 1)) < 0.05),
        'the stock text where it is in device pixels');
      // its width follows the advances, which the metafile records in
      // whole logical units
      mpaths := PaintedPaths(mapped);
      if (length(paths) = 1) and
         (length(mpaths) = 1) then
      begin
        b1 := PathBox(paths[0]);
        b2 := PathBox(mpaths[0]);
        Check((Abs(b1.Left - b2.Left) < 0.02) and
              (Abs(b1.Top - b2.Top) < 0.02) and
              (Abs(b1.Height - b2.Height) < 0.02), 'its background too');
      end
      else
        Check(false, 'its background too');
    end;
  end;
  txt := DefaultFontEmf;
  Check(LastFontSize(txt, '(Stock) Tj') > 0, 'the default font drawn');
  Check(Abs(LastFontSize(txt, '(Stock) Tj') - LastFontSize(
    StockFontEmf(SYSTEM_FONT, false, 1), '(Stock) Tj')) < 0.01,
    'in the size of SYSTEM_FONT');
  // a map mode set after the font: still of device pixels, the default
  // font of the start as one selected
  Check(Abs(LastFontSize(DefaultFontEmf(true), '(Stock) Tj') -
    LastFontSize(txt, '(Stock) Tj')) < 0.01, 'the default font after a map mode');
  Check(Abs(LastFontSize(DefaultFontEmf(true, true), '(Stock) Tj') -
    LastFontSize(txt, '(Stock) Tj')) < 0.01, 'a stock font after a map mode');
end;

// a polygon on 10..50, then a clip and text or a shape, recorded at K
// logical units per pixel, VX < 0 mirroring X - Kind:
// 0 a region of device pixels 0..90 intersected with 10..50, then text
// 1 the rectangle 10..50 of an ETO_CLIPPED ExtTextOut
// 2 IntersectClipRect 10..50 alone, then a rectangle and text
// 3 the region alone, then text
// 4 10..70 intersected with 0..50, then a rectangle
// 5 IntersectClipRect 10..50 between SaveDC and RestoreDC, then text
// 6 10..20 intersected with 30..40, then a rectangle
function ClipBoxEmf(Kind, K, VX: integer): RawUtf8;
var
  mf: TMetaFile;
  mc: TMetaFileCanvas;
  r: TRect;
  pts: array[0..3] of TPoint;
  i: integer;
  dc: HDC;
  rgn: HRGN;
begin
  mf := TMetaFile.Create;
  try
    mf.Width := 100;
    mf.Height := 100;
    mc := TMetaFileCanvas.Create(mf, 0);
    try
      dc := mc.Handle;
      if K > 1 then
      begin
        SetMapMode(dc, MM_ANISOTROPIC);
        SetWindowExtEx(dc, 100 * K, 100 * K, nil);
        SetViewportExtEx(dc, VX, 100, nil);
        SetViewportOrgEx(dc, 60 * ord(VX < 0), 0, nil);
      end;
      // GDI's default brush: the canvas of mormot.ui.core selects none
      SelectObject(dc, GetStockObject(WHITE_BRUSH));
      for i := 0 to 3 do
      begin
        pts[i].X := (10 + 40 * ord(i in [1, 2])) * K;
        pts[i].Y := (10 + 40 * ord(i >= 2)) * K;
      end;
      Polygon(dc, pts, 4);
      if Kind in [0, 3] then
      begin
        rgn := CreateRectRgn(0, 0, 90, 90); // device pixels
        SelectClipRgn(dc, rgn);
        DeleteObject(rgn);
      end;
      if Kind = 5 then
        SaveDC(dc);
      case Kind of
        0, 2, 5:
          IntersectClipRect(dc, 10 * K, 10 * K, 50 * K, 50 * K);
        4:
          begin
            IntersectClipRect(dc, 10 * K, 10 * K, 70 * K, 70 * K);
            IntersectClipRect(dc, 0, 0, 50 * K, 50 * K);
          end;
        6:
          begin
            IntersectClipRect(dc, 10 * K, 10 * K, 20 * K, 20 * K);
            IntersectClipRect(dc, 30 * K, 30 * K, 40 * K, 40 * K);
          end;
      end;
      if Kind = 5 then
        RestoreDC(dc, -1);
      if Kind in [2, 4, 6] then
        Rectangle(dc, 0, 0, 90 * K, 90 * K);
      if Kind = 1 then
      begin
        r.Left := 10 * K;
        r.Top := 10 * K;
        r.Right := 50 * K;
        r.Bottom := 50 * K;
        ExtTextOutW(dc, 5 * K, 5 * K, ETO_CLIPPED, @r, 'Clipped', 7, nil);
      end
      else if Kind in [0, 2, 3, 5] then
        TextOutW(dc, 5 * K, 5 * K, 'Clipped', 7);
    finally
      mc.Free;
    end;
    result := RenderedEmf(mf); // tcAlwaysClip
  finally
    mf.Free;
  end;
end;

// the last clip rectangle (re h W) before Before in Txt, normalized, and
// the position of its W; false if none
function LastClip(const Txt: RawUtf8; Before: PtrInt; out Box: TPdfBox;
  out At: PtrInt): boolean;
var
  p, l: PtrInt;
  line: RawUtf8;
  v: array[0..3] of double;
  i: integer;
begin
  result := false;
  p := PosEx(' re'#10'h'#10'W'#10, Txt);
  while (p > 0) and
        (p < Before) do
  begin
    l := p;
    while (l > 1) and
          (Txt[l - 1] <> #10) do
      dec(l);
    line := copy(Txt, l, p - l);
    for i := 0 to 3 do
      v[i] := GetExtended(pointer(GetCsvItem(pointer(line), i, ' ')));
    Box.Left := v[0];
    Box.Width := v[2];
    Box.Top := v[1];
    Box.Height := v[3];
    if Box.Width < 0 then
    begin
      Box.Left := Box.Left + Box.Width;
      Box.Width := -Box.Width;
    end;
    if Box.Height < 0 then
    begin
      Box.Top := Box.Top + Box.Height;
      Box.Height := -Box.Height;
    end;
    At := p + 6;
    result := true;
    p := PosEx(' re'#10'h'#10'W'#10, Txt, p + 1);
  end;
end;

// the clip at At still holds at Pos: no Q between them
function ClipHolds(const Txt: RawUtf8; At, Pos: PtrInt): boolean;
var
  q: PtrInt;
begin
  q := PosEx(#10'Q'#10, Txt, At);
  result := (Pos > At) and
            ((q = 0) or
             (q > Pos));
end;

procedure TTestUiPdf.EmfClipBoxes;
const
  SCALE: array[0..2] of integer = (1, 10, 10);
  VIEW: array[0..2] of integer = (100, 100, -100);
var
  kind, s: integer;
  txt: RawUtf8;
  paths: TRawUtf8DynArray;
  poly, clip: TPdfBox;
  bt, paint, at: PtrInt;
  msg: string;
begin
  { the clip of IntersectClipRect and of an ETO_CLIPPED ExtTextOut is the
    exclusive rectangle, on the box of a polygon of the same points:
    IntersectClipRect clipped nothing without a region and to an empty
    box after one, as did any text after a region, and BoxI took a
    logical unit off both rectangles; the region of device pixels was
    mapped as logical units, ten times too small at 10 units per pixel }
  for kind := 0 to 6 do
    for s := 0 to high(SCALE) do
    begin
      msg := Utf8ToString(FormatUtf8('kind % at % units per pixel, view %',
        [kind, SCALE[s], VIEW[s]]));
      txt := ClipBoxEmf(kind, SCALE[s], VIEW[s]);
      paths := PaintedPaths(txt);
      if CheckFailed(length(paths) > 0, msg) then
        continue;
      poly := PathBox(paths[0]);
      bt := PosEx(#10'BT'#10, txt);
      paint := PosEx(#10'B'#10, txt, PosEx(#10'B'#10, txt) + 1); // the rectangle
      case kind of
        0, 1, 2:
          Check(LastClip(txt, bt, clip, at) and
                SameBox(clip, poly) and
                ClipHolds(txt, at, bt), msg);
        3:
          Check(LastClip(txt, bt, clip, at) and
                SameBox(clip, PdfBox(0, 842 - 67.5, 67.5, 67.5)) and
                ClipHolds(txt, at, bt), msg);
        4:
          Check(LastClip(txt, paint, clip, at) and
                SameBox(clip, poly) and
                ClipHolds(txt, at, paint), msg);
        5: // the text drawn, no clip left at it
          Check((bt > 0) and
                (not LastClip(txt, bt, clip, at) or
                 not ClipHolds(txt, at, bt)), msg);
        6:
          Check(LastClip(txt, paint, clip, at) and
                (clip.Width * clip.Height = 0) and
                ClipHolds(txt, at, paint), msg);
      end;
      if kind = 2 then // the shape too
        Check(LastClip(txt, paint, clip, at) and
              SameBox(clip, poly) and
              ClipHolds(txt, at, paint), msg);
    end;
end;

// a polygon on 10..50 and four shapes on the same box under a world scale
// World (GM_ADVANCED), at K units per pixel, rendered at the scale Render
function WorldBoxEmf(World: single; K: integer; Render: single): RawUtf8;
var
  mf: TMetaFile;
  mc: TMetaFileCanvas;
  xf: TXForm;
  r: TRect;
  pts: array[0..3] of TPoint;
  i: integer;
  dc: HDC;
begin
  mf := TMetaFile.Create;
  try
    mf.Width := 200;
    mf.Height := 200;
    mc := TMetaFileCanvas.Create(mf, 0);
    try
      dc := mc.Handle;
      if K > 1 then
      begin
        SetMapMode(dc, MM_ANISOTROPIC);
        SetWindowExtEx(dc, 100 * K, 100 * K, nil);
        SetViewportExtEx(dc, 100, 100, nil);
      end;
      SetGraphicsMode(dc, GM_ADVANCED);
      FillChar(xf, SizeOf(xf), 0);
      xf.eM11 := World;
      xf.eM22 := World;
      SetWorldTransform(dc, xf);
      for i := 0 to 3 do
      begin
        pts[i].X := (10 + 40 * ord(i in [1, 2])) * K;
        pts[i].Y := (10 + 40 * ord(i >= 2)) * K;
      end;
      Polygon(dc, pts, 4);
      Rectangle(dc, 10 * K, 10 * K, 50 * K, 50 * K);
      Ellipse(dc, 10 * K, 10 * K, 50 * K, 50 * K);
      RoundRect(dc, 10 * K, 10 * K, 50 * K, 50 * K, 16 * K, 16 * K);
      r.Left := 10 * K;
      r.Top := 10 * K;
      r.Right := 50 * K;
      r.Bottom := 50 * K;
      FillRect(dc, r, GetStockObject(BLACK_BRUSH));
    finally
      mc.Free;
    end;
    result := RenderedEmf(mf, 0, 0, tcAlwaysClip, Render, Render);
  finally
    mf.Free;
  end;
end;

procedure TTestUiPdf.EmfWorldBoxes;
const
  WORLD: array[0..4] of single = (1, 2, 0.5, 3, 1.5);
  RENDER: array[0..1] of single = (1, -1);
  PX = 0.75; // one device pixel at 96 dpi
var
  w, k, i, s: integer;
  paths: TRawUtf8DynArray;
  poly, incl, b: TPdfBox;
  msg: string;
begin
  { GM_ADVANCED records Rectangle, Ellipse and RoundRect as called and GDI
    paints them with the right and bottom edges: 81 device pixels for
    10..50 under a world scale of 2, 21 under 0.5 (measured on a memory
    DC). BoxInclI added one logical unit per device pixel of the map mode,
    not divided by the world factor: 82 and 20.5. FillRect stays exclusive.
    Rendered at a negative scale, the device's right and bottom are the
    left and top of the page }
  for s := 0 to high(RENDER) do
  for k := 1 to 2 do
    for w := 0 to high(WORLD) do
    begin
      msg := Utf8ToString(FormatUtf8('world % at % units per pixel, scale %',
        [WORLD[w], 1 + 9 * (k - 1), RENDER[s]]));
      paths := PaintedPaths(WorldBoxEmf(WORLD[w], 1 + 9 * (k - 1), RENDER[s]));
      if CheckFailed(length(paths) = 5, msg) then
        continue;
      poly := PathBox(paths[0]);
      // one device pixel more, right and bottom
      if RENDER[s] > 0 then
        incl := PdfBox(poly.Left, poly.Top - PX, poly.Width + PX,
          poly.Height + PX)
      else
        incl := PdfBox(poly.Left - PX, poly.Top, poly.Width + PX,
          poly.Height + PX);
      for i := 1 to 4 do
      begin
        b := PathBox(paths[i]);
        if i = 4 then
          Check(SameBox(b, poly), msg) // FillRect
        else
          Check(SameBox(b, incl), msg);
      end;
    end;
end;

// a bitmap on 10..50 at K logical units per pixel, alone in the metafile
function BitmapBoundsEmf(K: integer): RawUtf8;
var
  mf: TMetaFile;
  mc: TMetaFileCanvas;
  bmi: TBitmapInfo;
  pix: array[0..15] of cardinal;
  i: integer;
begin
  mf := TMetaFile.Create;
  try
    mf.Width := 100;
    mf.Height := 100;
    mc := TMetaFileCanvas.Create(mf, 0);
    try
      if K > 1 then
      begin
        SetMapMode(mc.Handle, MM_ANISOTROPIC);
        SetWindowExtEx(mc.Handle, 100 * K, 100 * K, nil);
        SetViewportExtEx(mc.Handle, 100, 100, nil);
      end;
      FillChar(bmi, SizeOf(bmi), 0);
      bmi.bmiHeader.biSize := SizeOf(bmi.bmiHeader);
      bmi.bmiHeader.biWidth := 4;
      bmi.bmiHeader.biHeight := 4;
      bmi.bmiHeader.biPlanes := 1;
      bmi.bmiHeader.biBitCount := 32;
      for i := 0 to high(pix) do
        pix[i] := cardinal(i) * $00101010;
      StretchDIBits(mc.Handle, 10 * K, 10 * K, 40 * K, 40 * K, 0, 0, 4, 4,
        @pix, bmi, DIB_RGB_COLORS, SRCCOPY);
    finally
      mc.Free;
    end;
    result := RenderedEmf(mf);
  finally
    mf.Free;
  end;
end;

// text in Arial of 20 device pixels at K logical units per pixel, rendered
// with tcClipExplicit: clipped to the bounds of its record
function TextBoundsEmf(K: integer): RawUtf8;
var
  mf: TMetaFile;
  mc: TMetaFileCanvas;
  lf: TLogFontW;
  f: HFONT;
begin
  FillChar(lf, SizeOf(lf), 0);
  lf.lfHeight := -20 * K;
  Utf8ToWideChar(@lf.lfFaceName, 'Arial');
  f := CreateFontIndirectW(lf);
  mf := TMetaFile.Create;
  try
    mf.Width := 200;
    mf.Height := 100;
    mc := TMetaFileCanvas.Create(mf, 0);
    try
      if K > 1 then
      begin
        SetMapMode(mc.Handle, MM_ANISOTROPIC);
        SetWindowExtEx(mc.Handle, 100 * K, 100 * K, nil);
        SetViewportExtEx(mc.Handle, 100, 100, nil);
      end;
      SelectObject(mc.Handle, f);
      SetBkMode(mc.Handle, TRANSPARENT);
      TextOutW(mc.Handle, 10 * K, 10 * K, 'Bounds', 6);
      SelectObject(mc.Handle, GetStockObject(SYSTEM_FONT));
    finally
      mc.Free;
    end;
    result := RenderedEmf(mf, 0, 0, tcClipExplicit);
  finally
    mf.Free;
    DeleteObject(f);
  end;
end;

// the content stream of the page: the first stream of Txt
function FirstStream(const Txt: RawUtf8): RawUtf8;
var
  p: PtrInt;
begin
  p := PosEx('stream'#10, Txt);
  result := copy(Txt, p, PosEx('endstream', Txt, p) - p);
end;

procedure TTestUiPdf.EmfBitmapBounds;
var
  px, mapped: RawUtf8;
  clip, b: TPdfBox;
  at: PtrInt;
  k: integer;
begin
  { the bounds of EMR_HEADER clip a bitmap without a region: device pixels,
    the right and bottom ones included, which BoxI took as exclusive
    logical units less one - a bitmap at the edge lost two pixels }
  for k := 0 to 1 do
  begin
    px := FirstStream(BitmapBoundsEmf(1 + 9 * k));
    Check((PosEx(' Do'#10, px) > 0) and
          (Abs(OperandAt(px, #10'W'#10, 0, 2) - OperandAt(px, ' cm'#10, 0, 0)) < 0.02) and
          (Abs(OperandAt(px, #10'W'#10, 0, 3) - OperandAt(px, ' cm'#10, 0, 3)) < 0.02) and
          (Abs(OperandAt(px, #10'W'#10, 0, 0) - OperandAt(px, ' cm'#10, 0, 4)) < 0.02) and
          (Abs(OperandAt(px, #10'W'#10, 0, 1) - OperandAt(px, ' cm'#10, 0, 5)) < 0.02),
      'the bitmap within its clip');
  end;
  { the bounds of an ExtTextOut, tcClipExplicit, are device pixels too, but
    were mapped as logical units: ten times too small at 10 per pixel }
  px := TextBoundsEmf(1);
  mapped := TextBoundsEmf(10);
  Check(LastClip(px, PosEx(#10'BT'#10, px), clip, at) and
        (clip.Width > 20), 'the text clipped to its bounds');
  Check(LastClip(mapped, PosEx(#10'BT'#10, mapped), b, at) and
        SameBox(b, clip), 'the same bounds at 10 units per pixel');
end;

// a bitmap on 10..50 after an empty clip: two disjoint IntersectClipRect
// (Kind 0) or SelectClipRgn of an empty region (Kind 1)
function EmptyClipEmf(Kind: integer): RawUtf8;
var
  mf: TMetaFile;
  mc: TMetaFileCanvas;
  bmi: TBitmapInfo;
  pix: array[0..15] of cardinal;
  i: integer;
  rgn: HRGN;
begin
  mf := TMetaFile.Create;
  try
    mf.Width := 100;
    mf.Height := 100;
    mc := TMetaFileCanvas.Create(mf, 0);
    try
      if Kind = 0 then
      begin
        IntersectClipRect(mc.Handle, 10, 10, 20, 20);
        IntersectClipRect(mc.Handle, 30, 30, 40, 40);
      end
      else
      begin
        rgn := CreateRectRgn(0, 0, 0, 0);
        SelectClipRgn(mc.Handle, rgn);
        DeleteObject(rgn);
      end;
      FillChar(bmi, SizeOf(bmi), 0);
      bmi.bmiHeader.biSize := SizeOf(bmi.bmiHeader);
      bmi.bmiHeader.biWidth := 4;
      bmi.bmiHeader.biHeight := 4;
      bmi.bmiHeader.biPlanes := 1;
      bmi.bmiHeader.biBitCount := 32;
      for i := 0 to high(pix) do
        pix[i] := cardinal(i) * $00101010;
      StretchDIBits(mc.Handle, 10, 10, 40, 40, 0, 0, 4, 4,
        @pix, bmi, DIB_RGB_COLORS, SRCCOPY);
    finally
      mc.Free;
    end;
    result := RenderedEmf(mf);
  finally
    mf.Free;
  end;
end;

procedure TTestUiPdf.EmfEmptyClip;
var
  k: integer;
  txt: RawUtf8;
  clip: TPdfBox;
  draw, at: PtrInt;
begin
  { GDI records SelectClipRgn of an empty region as EMR_EXTSELECTCLIPRGN
    without a rectangle: its clip was 'n h W n', no path at all, which a
    viewer may take as no clip; it is an empty box now, as two disjoint
    IntersectClipRect give - the bitmap after it is clipped away }
  for k := 0 to 1 do
  begin
    txt := EmptyClipEmf(k);
    draw := PosEx(' Do'#10, txt);
    CheckUtf8((draw > 0) and
              LastClip(txt, draw, clip, at) and
              (clip.Width * clip.Height = 0) and
              ClipHolds(txt, at, draw),
      'kind %: the bitmap under an empty clip', [k]);
  end;
end;

// a rectangle and text under the world transform M11, M12, M21, M22 moved
// to 300,100; Prior: after a scale by 2 and a move by 50
function WorldRotationEmf(M11, M12, M21, M22: single; Prior: boolean): RawUtf8;
var
  mf: TMetaFile;
  mc: TMetaFileCanvas;
  xf: TXForm;
  lf: TLogFontW;
  f: HFONT;
  dc: HDC;
begin
  FillChar(lf, SizeOf(lf), 0);
  lf.lfHeight := -20;
  Utf8ToWideChar(@lf.lfFaceName, 'Arial');
  f := CreateFontIndirectW(lf);
  mf := TMetaFile.Create;
  try
    mf.Width := 400;
    mf.Height := 400;
    mc := TMetaFileCanvas.Create(mf, 0);
    try
      dc := mc.Handle;
      SetGraphicsMode(dc, GM_ADVANCED);
      SelectObject(dc, f);
      SetBkMode(dc, TRANSPARENT);
      FillChar(xf, SizeOf(xf), 0);
      if Prior then
      begin
        xf.eM11 := 2;
        xf.eM22 := 2;
        xf.eDx := 50;
        xf.eDy := 50;
        SetWorldTransform(dc, xf);
      end;
      xf.eM11 := M11;
      xf.eM12 := M12;
      xf.eM21 := M21;
      xf.eM22 := M22;
      xf.eDx := 300;
      xf.eDy := 100;
      SetWorldTransform(dc, xf);
      Rectangle(dc, 10, 10, 50, 50);
      TextOutW(dc, 40, 40, 'Turned', 6);
      SelectObject(dc, GetStockObject(SYSTEM_FONT));
    finally
      mc.Free;
    end;
    result := RenderedEmf(mf);
  finally
    mf.Free;
    DeleteObject(f);
  end;
end;

procedure TTestUiPdf.EmfWorldRotation;
const
  // a rotation by 90 and by 30 degrees, a shear
  M: array[0..2, 0..3] of single = ((0, 1, -1, 0),
    (0.866025, 0.5, -0.5, 0.866025), (1, 0, 0.5, 1));
var
  i: integer;
  fresh, prior: RawUtf8;
  a, b: TRawUtf8DynArray;
  msg: string;
begin
  { a rotation or a shear kept the scale and the move of the transform
    before it: what was drawn depended on it (the turned text of emf_world
    twice its size); without the factor and offset, the same drawing.
    The text matrix negated all four terms: right at 90 and 270 degrees
    only, a text at 30 degrees was drawn at 150 }
  for i := 0 to high(M) do
  begin
    msg := Utf8ToString(FormatUtf8('matrix %', [i]));
    fresh := WorldRotationEmf(M[i, 0], M[i, 1], M[i, 2], M[i, 3], false);
    prior := WorldRotationEmf(M[i, 0], M[i, 1], M[i, 2], M[i, 3], true);
    a := PaintedPaths(fresh);
    b := PaintedPaths(prior);
    Check((length(a) = 1) and
          (length(b) = 1) and
          SameBox(PathBox(a[0]), PathBox(b[0])), msg);
    CheckEqual(LastTextState(prior, '(Turned) Tj'),
      LastTextState(fresh, '(Turned) Tj'), StringToUtf8(msg));
    // the text matrix of a rotation: Y goes down in GDI, up in PDF
    if i < 2 then
      Check((Abs(OperandAt(fresh, ' Tm'#10, 0, 0) - M[i, 0]) < 0.01) and
            (Abs(OperandAt(fresh, ' Tm'#10, 0, 1) + M[i, 1]) < 0.01) and
            (Abs(OperandAt(fresh, ' Tm'#10, 0, 2) + M[i, 2]) < 0.01) and
            (Abs(OperandAt(fresh, ' Tm'#10, 0, 3) - M[i, 3]) < 0.01),
        msg + ': the text turned as GDI turns it');
  end;
end;

// a rectangle 10..50 with a pen 3 wide and text at 40,40 under the world
// scale M11, M22, moved back into the picture where negative, the viewport's
// origin at 20,10; Reference: the same rectangle and pen at the page's
// coordinates, no transform, and the text aligned where GDI's mirrored one is
function WorldReflectionEmf(M11, M22: single; Reference: boolean): RawUtf8;
var
  mf: TMetaFile;
  mc: TMetaFileCanvas;
  xf: TXForm;
  lf: TLogFontW;
  f: HFONT;
  pen: HPEN;
  dc: HDC;
  dx, dy: single;
  x1, x2, y1, y2: integer;
begin
  FillChar(lf, SizeOf(lf), 0);
  lf.lfHeight := -20;
  lf.lfUnderline := 1;
  Utf8ToWideChar(@lf.lfFaceName, 'Arial');
  f := CreateFontIndirectW(lf);
  dx := 100 * Abs(M11) * ord(M11 < 0);
  dy := 100 * Abs(M22) * ord(M22 < 0);
  if Reference then
    pen := CreatePen(PS_SOLID, round(3 * Abs(M11)), 0)
  else
    pen := CreatePen(PS_SOLID, 3, 0);
  mf := TMetaFile.Create;
  try
    mf.Width := 400;
    mf.Height := 400;
    mc := TMetaFileCanvas.Create(mf, 0);
    try
      dc := mc.Handle;
      SetGraphicsMode(dc, GM_ADVANCED);
      SetViewportOrgEx(dc, 20, 10, nil);
      SelectObject(dc, f);
      SelectObject(dc, pen);
      SetBkMode(dc, TRANSPARENT);
      x1 := round(M11 * 10 + dx);
      x2 := round(M11 * 50 + dx);
      y1 := round(M22 * 10 + dy);
      y2 := round(M22 * 50 + dy);
      if Reference then
      begin
        Rectangle(dc, MinPtrInt(x1, x2), MinPtrInt(y1, y2),
          MaxPtrInt(x1, x2), MaxPtrInt(y1, y2));
        // mirrored on X, the text ends at the reference point; on Y, it
        // stands on it
        if (M11 < 0) <> (M22 < 0) then
        begin
          SetTextAlign(dc, TA_RIGHT * ord(M11 < 0) + TA_BOTTOM * ord(M22 < 0));
          TextOutW(dc, round(M11 * 40 + dx), round(M22 * 40 + dy), 'Mirror', 6);
        end;
      end
      else
      begin
        FillChar(xf, SizeOf(xf), 0);
        xf.eM11 := M11;
        xf.eM22 := M22;
        xf.eDx := dx;
        xf.eDy := dy;
        SetWorldTransform(dc, xf);
        Rectangle(dc, 10, 10, 50, 50);
        if (M11 < 0) and
           (M22 < 0) then
          SetTextAlign(dc, TA_BASELINE); // the glyphs' start: the point
        TextOutW(dc, 40, 40, 'Mirror', 6);
      end;
      SelectObject(dc, GetStockObject(SYSTEM_FONT));
      SelectObject(dc, GetStockObject(BLACK_PEN));
    finally
      mc.Free;
    end;
    result := RenderedEmf(mf);
  finally
    mf.Free;
    DeleteObject(f);
    DeleteObject(pen);
  end;
end;

// underlined text turned by 90 degrees (lfEscapement) under the world scale
// M11, M22, moved back into the picture; InPath: filled as a GDI path
function MirroredTurnedEmf(M11, M22: single; InPath: boolean): RawUtf8;
var
  mf: TMetaFile;
  mc: TMetaFileCanvas;
  xf: TXForm;
  lf: TLogFontW;
  f: HFONT;
  dc: HDC;
begin
  FillChar(lf, SizeOf(lf), 0);
  lf.lfHeight := -20;
  lf.lfEscapement := 900;
  lf.lfUnderline := 1;
  Utf8ToWideChar(@lf.lfFaceName, 'Arial');
  f := CreateFontIndirectW(lf);
  mf := TMetaFile.Create;
  try
    mf.Width := 400;
    mf.Height := 400;
    mc := TMetaFileCanvas.Create(mf, 0);
    try
      dc := mc.Handle;
      SetGraphicsMode(dc, GM_ADVANCED);
      SelectObject(dc, f);
      SelectObject(dc, GetStockObject(WHITE_BRUSH)); // the path filled
      SetBkMode(dc, TRANSPARENT);
      FillChar(xf, SizeOf(xf), 0);
      xf.eM11 := M11;
      xf.eM22 := M22;
      xf.eDx := 200 * ord(M11 < 0);
      xf.eDy := 200 * ord(M22 < 0);
      SetWorldTransform(dc, xf);
      if InPath then
        BeginPath(dc);
      TextOutW(dc, 60, 120, 'Turned', 6);
      if InPath then
      begin
        EndPath(dc);
        FillPath(dc);
      end;
      SelectObject(dc, GetStockObject(SYSTEM_FONT));
    finally
      mc.Free;
    end;
    result := RenderedEmf(mf);
  finally
    mf.Free;
    DeleteObject(f);
  end;
end;

// the lowest and highest projection of the l points of Path on the line of
// the glyphs (Tm of Txt): along it from where they start
procedure GlyphProjections(const Txt, Path: RawUtf8; out Lo, Hi: double);
var
  lines: TRawUtf8DynArray;
  i: PtrInt;
  a, b, e, f, n, x, y, d: double;
begin
  a := OperandAt(Txt, ' Tm'#10, 0, 0);
  b := OperandAt(Txt, ' Tm'#10, 0, 1);
  e := OperandAt(Txt, ' Tm'#10, 0, 4);
  f := OperandAt(Txt, ' Tm'#10, 0, 5);
  n := Sqrt(a * a + b * b);
  Lo := 1E9;
  Hi := -1E9;
  lines := nil;
  CsvToRawUtf8DynArray(pointer(Path), lines, #10);
  for i := 0 to high(lines) do
    if (length(lines[i]) > 2) and
       (copy(lines[i], length(lines[i]) - 1, 2) = ' l') then
    begin
      x := GetExtended(pointer(GetCsvItem(pointer(lines[i]), 0, ' ')));
      y := GetExtended(pointer(GetCsvItem(pointer(lines[i]), 1, ' ')));
      d := ((x - e) * a + (y - f) * b) / n;
      if d < Lo then
        Lo := d;
      if d > Hi then
        Hi := d;
    end;
end;

procedure TTestUiPdf.EmfWorldReflection;
const
  M: array[0..4, 0..1] of single = ((-1, 1), (1, -1), (-1, -1), (-2, -2),
    (-1, -2));
var
  i, k: integer;
  lo, hi: double;
  txt, ref: RawUtf8;
  a, b: TRawUtf8DynArray;
  msg: string;
begin
  { a reflection (a negative scale, no shear) was not applied at all: what
    was drawn under it stayed where it was. A scale with negative factors
    mirrors the shapes on the page, with a positive line width; a turn by
    180 degrees (both negative) turns the text too, at the scale's size.
    The world transform comes before the viewport's origin: it was applied
    after it; and the upright glyphs stand where GDI's mirrored ones are }
  for i := 0 to high(M) do
  begin
    msg := Utf8ToString(FormatUtf8('scale % %', [M[i, 0], M[i, 1]]));
    txt := WorldReflectionEmf(M[i, 0], M[i, 1], false);
    ref := WorldReflectionEmf(M[i, 0], M[i, 1], true);
    a := PaintedPaths(txt);
    b := PaintedPaths(ref);
    Check((length(a) >= 1) and
          (length(b) >= 1) and
          SameBox(PathBox(a[0]), PathBox(b[0])), msg);
    Check(Abs(OperandAt(txt, ' w'#10, 0, 0) - OperandAt(ref, ' w'#10, 0, 0)) < 0.01,
      msg + ': the line width');
    if (M[i, 0] < 0) and
       (M[i, 1] < 0) then
    begin
      // the device point of 40,40 under the scale, at 0.75 pt per pixel
      Check((OperandAt(txt, ' Tm'#10, 0, 0) < 0) and
            (OperandAt(txt, ' Tm'#10, 0, 3) < 0) and
            (Abs(OperandAt(txt, ' Tm'#10, 0, 4) -
              (M[i, 0] * 40 + 100 * Abs(M[i, 0]) + 20) * 0.75) < 0.05) and
            (Abs(OperandAt(txt, ' Tm'#10, 0, 5) - (842 -
              (M[i, 1] * 40 + 100 * Abs(M[i, 1]) + 10) * 0.75)) < 0.05),
        msg + ': the text turned by 180 degrees');
      Check(Abs(LastFontSize(txt, '(Mirror) Tj') * Abs(OperandAt(txt, ' Tm'#10, 0, 0)) -
        15 * Abs(M[i, 1])) < 0.05, msg + ': in the size of the scale');
      // its underline turned with it: to the left, above the baseline
      if length(a) = 2 then
      begin
        GlyphProjections(txt, a[1], lo, hi);
        Check((lo > -0.5) and
              (hi > 5) and
              (PathBox(a[1]).Top > OperandAt(txt, ' Tm'#10, 0, 5)),
          msg + ': its underline turned');
      end
      else
        Check(false, msg + ': its underline turned');
      // and under a font's angle, which turns the glyphs without the world
      for k := 0 to 1 do
      begin
        txt := MirroredTurnedEmf(M[i, 0], M[i, 1], k = 1);
        a := PaintedPaths(txt);
        if length(a) = 0 then
          Check(false, msg + ': the turned underline drawn')
        else
        begin
          GlyphProjections(txt, a[0], lo, hi);
          Check((lo > -0.5) and
                (hi > 5), msg + ': the underline along the font''s glyphs');
        end;
      end;
    end
    else
    begin
      Check((Abs(OperandAt(txt, ' Td'#10, 0, 0) - OperandAt(ref, ' Td'#10, 0, 0)) < 0.05) and
            (Abs(OperandAt(txt, ' Td'#10, 0, 1) - OperandAt(ref, ' Td'#10, 0, 1)) < 0.05),
        msg + ': the text where GDI mirrors it');
      Check((length(a) = 2) and
            (length(b) = 2) and
            SameBox(PathBox(a[1]), PathBox(b[1])), msg + ': its underline');
      // turned by the font: the underline, alone or a figure of a path,
      // goes the way the glyphs go from their start
      for k := 0 to 1 do
      begin
        txt := MirroredTurnedEmf(M[i, 0], M[i, 1], k = 1);
        a := PaintedPaths(txt);
        if length(a) = 0 then
          Check(false, msg + ': the turned underline drawn')
        else
        begin
          GlyphProjections(txt, a[0], lo, hi);
          Check((lo > -0.5) and
                (hi > 5), msg + ': the turned underline along the glyphs');
        end;
      end;
    end;
  end;
end;

type
  TPdfCanvasAccess = class(TPdfCanvas); // MoveToI, LineToI

procedure TTestUiPdf.IntegerCoordinates;
var
  doc: TPdfDocument;
  pdf: RawByteString;
begin
  { the window, viewport and world factors were 0 until a metafile set
    them: MoveToI and LineToI of a descendant wrote NaN - see #712 }
  doc := TPdfDocument.Create;
  try
    doc.CompressionMethod := cmNone;
    doc.AddPage;
    TPdfCanvasAccess(doc.Canvas).MoveToI(100, 100);
    TPdfCanvasAccess(doc.Canvas).LineToI(200, 300);
    doc.Canvas.Stroke;
    pdf := SavedPdf(doc);
  finally
    doc.Free;
  end;
  Check(PosEx(#10'100 742 m'#10, pdf) > 0, 'MoveToI as MM_TEXT');
  Check(PosEx(#10'200 542 l'#10, pdf) > 0, 'LineToI as MM_TEXT');
  Check(PosEx('Nan', pdf) = 0, 'no NaN');
end;

procedure TTestUiPdf.EncryptionAes256;
{$ifndef NO_USE_PDFSECURITY}
const
  KNOWN = 'Hello AES-256 !'; // 15 bytes: one block once padded
var
  pdf: TPdfDocument;
  enc: TPdfEncryption;
  s, sub: RawByteString;
  key: THash256;
  aes: TAesCbc;
begin
  enc := TPdfEncryption.New(elAES_256, 'user', 'owner', PDF_PERMISSION_ALL);
  pdf := TPdfDocument.Create(false, 0, pdfaNone, enc);
  try
    pdf.CompressionMethod := cmNone;
    pdf.Info.Subject := KNOWN;
    pdf.AddPage;
    s := SavedPdf(pdf);
    key := TAesAccess(enc).fFileKey; // enc is owned by pdf: read it before
  finally
    pdf.Free;
  end;
  // revision 6 security handler, written as PDF 1.7 + Adobe extension level 8
  Check(copy(s, 1, 8) = '%PDF-1.7', 'header');
  Check(PosEx('/V 5', s) > 0, 'V');
  Check(PosEx('/R 6', s) > 0, 'R');
  Check(PosEx('/AESV3', s) > 0, 'crypt filter');
  Check(PosEx('/ExtensionLevel 8', s) > 0, 'Adobe extension');
  Check(PosEx('/Perms', s) > 0, 'Perms');
  // each string is IV + AES-256-CBC + PKCS#7 padding with the file key
  sub := PdfStringAfter(s, '/Subject');
  if not CheckEqual(length(sub), 16 + 16, 'IV and one padded block') then
    exit;
  aes := TAesCbc.Create(key, 256);
  try
    Check(aes.DecryptPkcs7(sub, {IVAtBeginning=}true) = KNOWN, 'decrypted');
  finally
    aes.Free;
  end;
  FillCharFast(key, SizeOf(key), 0);
end;
{$else}
begin
end;
{$endif NO_USE_PDFSECURITY}

procedure TTestUiPdf.Pdf20File;
var
  pdf: TPdfDocument;
  s: RawByteString;
  {$ifndef NO_USE_PDFSECURITY}
  refused: boolean;
  {$endif NO_USE_PDFSECURITY}
begin
  // PDF 2.0 without encryption: XMP metadata and file identifier
  pdf := TPdfDocument.Create;
  try
    pdf.GeneratePdf20File := true;
    pdf.Info.Title := 'PDF 2.0';
    pdf.AddPage;
    s := SavedPdf(pdf);
  finally
    pdf.Free;
  end;
  Check(copy(s, 1, 8) = '%PDF-2.0', 'header');
  Check(PosEx('/Metadata', s) > 0, 'XMP metadata');
  Check(PosEx('<dc:title>', s) > 0, 'title in XMP');
  Check(PosEx('/ID', s) > 0, 'file identifier');
  {$ifndef NO_USE_PDFSECURITY}
  // PDF 2.0 + AES-256: native, without the Adobe extension
  pdf := TPdfDocument.Create(false, 0, pdfaNone,
    TPdfEncryption.New(elAES_256, '', 'owner', PDF_PERMISSION_ALL));
  try
    pdf.GeneratePdf20File := true;
    pdf.AddPage;
    s := SavedPdf(pdf);
  finally
    pdf.Free;
  end;
  Check(copy(s, 1, 8) = '%PDF-2.0', 'header with AES');
  Check(PosEx('/R 6', s) > 0, 'revision 6');
  Check(PosEx('/Extensions', s) = 0, 'no Adobe extension in PDF 2.0');
  // PDF 2.0 + RC4: refused
  refused := false;
  pdf := TPdfDocument.Create(false, 0, pdfaNone,
    TPdfEncryption.New(elRC4_128, '', 'owner', PDF_PERMISSION_ALL));
  try
    pdf.GeneratePdf20File := true;
    pdf.AddPage;
    try
      SavedPdf(pdf);
    except
      on EPdfInvalidOperation do
        refused := true;
    end;
  finally
    pdf.Free;
  end;
  Check(refused, 'RC4 is not allowed in PDF 2.0');
  {$endif NO_USE_PDFSECURITY}
end;

// a document streamed from a 1.4 or 1.5 header, a page flushed: then on
// page 2 either vpEnforcePrintScaling, or GeneratePdf15File set
function StreamedAfterHeader(Pdf15, PrintScaling: boolean): RawByteString;
var
  pdf: TPdfDocument;
  stream: TMemoryStream;
begin
  stream := TMemoryStream.Create;
  try
    pdf := TPdfDocument.Create;
    try
      pdf.CompressionMethod := cmNone;
      pdf.GeneratePdf15File := Pdf15;
      pdf.SaveToStreamDirectBegin(stream);
      pdf.AddPage;
      pdf.SaveToStreamDirectPageFlush;
      pdf.AddPage;
      if PrintScaling then
        pdf.Root.ViewerPreference := [vpEnforcePrintScaling]
      else
        pdf.GeneratePdf15File := true;
      pdf.SaveToStreamDirectPageFlush;
      pdf.SaveToStreamDirectEnd;
    finally
      pdf.Free;
    end;
    SetString(result, PAnsiChar(stream.Memory), stream.Size);
  finally
    stream.Free;
  end;
end;

procedure TTestUiPdf.VersionAfterHeader;
var
  s: RawByteString;
begin
  // a format raised after the header: the catalog's /Version, written last
  s := StreamedAfterHeader(false, true);
  Check(copy(s, 1, 8) = '%PDF-1.4', 'print scaling: the header written');
  Check(PosEx('/Enforce', s) > 0, 'print scaling: /Enforce');
  Check(PosEx('/Version/1.6', s) > 0, 'print scaling: the catalog /Version');
  Check((PosEx('/XRef', s) = 0) and
        (PosEx(#10'xref'#10, s) > 0), 'print scaling: an xref table');
  // a 1.5 header keeps its cross-reference stream
  s := StreamedAfterHeader(true, true);
  Check((PosEx('/Version/1.6', s) > 0) and
        (PosEx('/XRef', s) > 0), 'print scaling: 1.5, an xref stream');
  // GeneratePdf15File set after the header: the file follows the header
  s := StreamedAfterHeader(false, false);
  Check((copy(s, 1, 8) = '%PDF-1.4') and
        (PosEx('/Version', s) = 0), 'GeneratePdf15File late: no version');
  Check((PosEx('/XRef', s) = 0) and
        (PosEx(#10'xref'#10, s) > 0), 'GeneratePdf15File late: an xref table');
end;

// one empty page saved at Level, with vpEnforcePrintScaling (1.6) or
// GeneratePdf15File (1.5)
function SavedAtLevel(Level: TPdfALevel; PrintScaling: boolean): RawByteString;
var
  pdf: TPdfDocument;
  stream: TMemoryStream;
begin
  stream := TMemoryStream.Create;
  try
    pdf := TPdfDocument.Create(false, 0, Level);
    try
      pdf.CompressionMethod := cmNone;
      if PrintScaling then
        pdf.Root.ViewerPreference := [vpEnforcePrintScaling]
      else
        pdf.GeneratePdf15File := true;
      pdf.AddPage;
      pdf.SaveToStream(stream);
    finally
      pdf.Free;
    end;
    SetString(result, PAnsiChar(stream.Memory), stream.Size);
  finally
    stream.Free;
  end;
end;

function HasXrefTable(const s: RawByteString): boolean;
begin
  result := (PosEx('/XRef', s) = 0) and
            (PosEx('/ObjStm', s) = 0) and
            (PosEx(#10'xref'#10, s) > 0) and
            (PosEx('trailer', s) > 0);
end;

procedure TTestUiPdf.PdfA1XrefTable;
var
  s: RawByteString;
begin
  // PDF/A-1 forbids an xref stream (veraPDF 6.1.4-3), whatever the header
  s := SavedAtLevel(pdfa1B, true);
  Check((copy(s, 1, 8) = '%PDF-1.6') and
        (PosEx('/Enforce', s) > 0) and
        HasXrefTable(s), 'PDF/A-1b print scaling: an xref table');
  s := SavedAtLevel(pdfa1A, false);
  Check((copy(s, 1, 8) = '%PDF-1.5') and
        HasXrefTable(s), 'PDF/A-1a GeneratePdf15File: an xref table');
  // the other levels keep their streams
  s := SavedAtLevel(pdfa2B, false);
  Check(PosEx('/XRef', s) > 0, 'PDF/A-2b: an xref stream');
  s := SavedAtLevel(pdfaNone, false);
  Check(PosEx('/XRef', s) > 0, 'GeneratePdf15File: an xref stream');
end;

procedure TTestUiPdf.WinAnsiUnhintedWidths;

  procedure FullWidth; // MS Gothic is fixed-width: 500, or 1000 for CJK chars
  const
    TXT: array[0..3] of WideChar = ('a', WideChar($d7), WideChar($30c6), #0);
  var
    pdf: TPdfDocumentAccess;
    s: RawByteString;
  begin
    pdf := TPdfDocumentAccess.Create(false, 1252);
    try
      if pdf.GetTrueTypeFontIndex('MS Gothic') < 0 then
      begin
        Check(true, 'MS Gothic not installed');
        exit;
      end;
      pdf.GeneratePdf15File := false;
      pdf.CompressionMethod := cmNone;
      pdf.AddPage;
      pdf.Canvas.SetFont('MS Gothic', 1000, [], DEFAULT_CHARSET);
      CheckEqual(round(pdf.Canvas.UnicodeTextWidth(@TXT)), 2500, 'measured');
      pdf.Canvas.TextOutW(20, 700, @TXT);
      s := SavedPdf(pdf);
    finally
      pdf.Free;
    end;
    Check(PosEx(' 1000 ]', s) > 0, 'WinAnsi /Widths');
    Check(PosEx('[1000]', s) > 0, 'Unicode /W');
  end;

var
  pdf: TPdfDocumentAccess;
  s: RawByteString;
  verdana: boolean;
begin
  // GDI hints its widths at lfHeight=-1000: Verdana "i" and "l" were 272, but
  // the hmtx table of the embedded font says 274 (PDF/A 6.2.11.5)
  pdf := TPdfDocumentAccess.Create(false, 1252, pdfa3B);
  try
    pdf.GeneratePdf15File := false;
    pdf.CompressionMethod := cmNone;
    pdf.StandardFontsReplace := false;
    pdf.AddPage;
    verdana := pdf.GetTrueTypeFontIndex('Verdana') >= 0;
    if verdana then
    begin
      pdf.Canvas.SetFont('Verdana', 1000, []);
      CheckSame(pdf.Canvas.TextWidth('i'), 274, 1E-3, 'Verdana i');
      CheckSame(pdf.Canvas.TextWidth('l'), 274, 1E-3, 'Verdana l');
      pdf.Canvas.SetFont('Verdana', 12, []);
      pdf.Canvas.TextOut(20, 700, 'il');
    end
    else
      Check(true, 'Verdana not installed');
    pdf.Canvas.SetFont('Arial', 1000, []);
    CheckSame(pdf.Canvas.TextWidth('i'), 222, 1E-3, 'Arial i unchanged');
    pdf.Canvas.SetFont('Arial', 12, []);
    pdf.Canvas.TextOut(20, 680, 'i');
    s := SavedPdf(pdf);
    if verdana then
      Check(PosEx('/Widths [274 0 0 274 ]', s) > 0, 'Verdana PDF widths');
    Check(PosEx('/Widths [222 ]', s) > 0, 'Arial PDF widths');
    Check(PosEx('/FontFile2 ', s) > 0, 'embedded TrueType font');
  finally
    pdf.Free;
  end;
  FullWidth;
end;

{$else}

implementation // void unit

{$endif HAS_UI_PDF}

end.

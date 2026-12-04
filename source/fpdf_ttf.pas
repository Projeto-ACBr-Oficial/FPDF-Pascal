unit fpdf_ttf;

{$I fpdf.inc}

// Reads a TrueType (.ttf) file for embedding in a PDF.
// Only plain sfnt/TrueType outlines are supported (no OpenType CFF).

interface

uses
  Classes, SysUtils;

type
  TFPDFTTFWidths = array [0..255] of Integer;
  TFPDFTTFUnicodes = array [0..255] of Integer;

  TFPDFTTFInfo = record
    PSName: String;                 // PostScript name, used as /BaseFont
    Desc: String;                   // descriptor entries, e.g. '/Ascent 905 /Descent -212 ...'
    Widths: TFPDFTTFWidths;         // width of codes 0..255, in 1/1000 em
    Unicodes: TFPDFTTFUnicodes;     // Unicode of each WinAnsi code, -1 when there is none
    FileData: AnsiString;           // whole font file, embedded in the PDF
  end;

  EFPDFTTFError = class(Exception);

procedure FPDFTTFLoadFile(const AFileName: String; out AInfo: TFPDFTTFInfo);

implementation

const
  // Unicode values of WinAnsi codes 128..159 (-1 = not defined)
  CP1252_HIGH: array [0..31] of Integer = (
    $20AC, -1, $201A, $0192, $201E, $2026, $2020, $2021,
    $02C6, $2030, $0160, $2039, $0152, -1, $017D, -1,
    -1, $2018, $2019, $201C, $201D, $2022, $2013, $2014,
    $02DC, $2122, $0161, $203A, $0153, -1, $017E, $0178);

  FONT_UNITS = 1000;

type
  TFPDFTTFReader = class
  private
    FData: AnsiString;
    FTags: array of String;
    FOffsets: array of Integer;
    FLengths: array of Integer;
    FUnitsPerEm: Integer;
    FNumHMetrics: Integer;
    FCmap: Integer;                 // offset of the chosen cmap subtable, -1 if none
    FCmapFormat: Integer;
    function U8(APos: Integer): Integer;
    function U16(APos: Integer): Integer;
    function S16(APos: Integer): Integer;
    function U32(APos: Integer): Integer;
    function FindTable(const ATag: String): Integer;
    function TableOffset(const ATag: String): Integer;
    function HasTable(const ATag: String): Boolean;
    procedure ReadTables;
    procedure FindCmap;
    function ScaleUnits(AValue: Integer): Integer;
    function GlyphForCode(ACode: Integer): Integer;
    function CmapFormat4(ACode: Integer): Integer;
    function CmapFormat0(ACode: Integer): Integer;
    function AdvanceOfGlyph(AGlyph: Integer): Integer;
    function NameFromPlatform(APlatform: Integer): String;
    function PostScriptName: String;
    function ItalicAngle: Integer;
    function IsFixedPitch: Boolean;
    function Weight: Integer;
    function IsItalicFlag: Boolean;
    function CapHeight: Integer;
    function BuildDescriptor: String;
    procedure FillMetrics(var AInfo: TFPDFTTFInfo);
  public
    constructor Create(const AData: AnsiString);
    procedure Read(out AInfo: TFPDFTTFInfo);
  end;

function CP1252CodeToUnicode(ACode: Integer): Integer;
begin
  Result := ACode;
  if ((ACode < 32) or (ACode = 127)) then
  begin
    Result := -1;
  end
  else if ((ACode >= 128) and (ACode <= 159)) then
  begin
    Result := CP1252_HIGH[ACode - 128];
  end;
end;

function IsNameChar(ACode: Integer): Boolean;
begin
  Result := (((ACode >= 48) and (ACode <= 57)) or
    ((ACode >= 65) and (ACode <= 90)) or
    ((ACode >= 97) and (ACode <= 122)) or
    (ACode = 45));
end;

procedure FPDFTTFLoadFile(const AFileName: String; out AInfo: TFPDFTTFInfo);
var
  vStream: TFileStream;
  vData: AnsiString;
  vReader: TFPDFTTFReader;
begin
  vStream := TFileStream.Create(AFileName, fmOpenRead or fmShareDenyWrite);
  try
    SetLength(vData, Integer(vStream.Size));
    if (vStream.Size > 0) then
    begin
      vStream.ReadBuffer(vData[1], Integer(vStream.Size));
    end;
  finally
    vStream.Free;
  end;

  vReader := TFPDFTTFReader.Create(vData);
  try
    vReader.Read(AInfo);
  finally
    vReader.Free;
  end;
end;

{ TFPDFTTFReader }

constructor TFPDFTTFReader.Create(const AData: AnsiString);
begin
  inherited Create;
  FData := AData;
  FCmap := -1;
  if (Length(FData) < 12) then
  begin
    raise EFPDFTTFError.Create('Font file is too small');
  end;
  if (Copy(FData, 1, 4) = 'OTTO') then
  begin
    raise EFPDFTTFError.Create('OpenType fonts with CFF outlines are not supported');
  end;
  ReadTables;
end;

function TFPDFTTFReader.U8(APos: Integer): Integer;
begin
  if ((APos < 0) or (APos >= Length(FData))) then
  begin
    raise EFPDFTTFError.Create('Invalid font data');
  end;
  Result := Ord(FData[APos + 1]);
end;

function TFPDFTTFReader.U16(APos: Integer): Integer;
begin
  Result := (U8(APos) shl 8) or U8(APos + 1);
end;

function TFPDFTTFReader.S16(APos: Integer): Integer;
begin
  Result := U16(APos);
  if (Result >= $8000) then
  begin
    Result := Result - $10000;
  end;
end;

function TFPDFTTFReader.U32(APos: Integer): Integer;
begin
  Result := (U16(APos) shl 16) or U16(APos + 2);
end;

procedure TFPDFTTFReader.ReadTables;
var
  i, vCount, vRecord: Integer;
begin
  vCount := U16(4);
  if (12 + 16 * vCount > Length(FData)) then
  begin
    raise EFPDFTTFError.Create('Invalid table directory');
  end;

  SetLength(FTags, vCount);
  SetLength(FOffsets, vCount);
  SetLength(FLengths, vCount);
  for i := 0 to vCount - 1 do
  begin
    vRecord := 12 + 16 * i;
    FTags[i] := Copy(FData, vRecord + 1, 4);
    FOffsets[i] := U32(vRecord + 8);
    FLengths[i] := U32(vRecord + 12);
  end;
end;

function TFPDFTTFReader.FindTable(const ATag: String): Integer;
var
  i: Integer;
begin
  Result := -1;
  for i := 0 to Length(FTags) - 1 do
  begin
    if (FTags[i] = ATag) then
    begin
      Result := i;
      Break;
    end;
  end;
end;

function TFPDFTTFReader.HasTable(const ATag: String): Boolean;
begin
  Result := (FindTable(ATag) >= 0);
end;

function TFPDFTTFReader.TableOffset(const ATag: String): Integer;
var
  vIndex: Integer;
begin
  vIndex := FindTable(ATag);
  if (vIndex < 0) then
  begin
    raise EFPDFTTFError.Create('Font table missing: ' + ATag);
  end;
  Result := FOffsets[vIndex];
end;

function TFPDFTTFReader.ScaleUnits(AValue: Integer): Integer;
begin
  Result := Integer(Round(AValue * FONT_UNITS / FUnitsPerEm));
end;

procedure TFPDFTTFReader.FindCmap;
var
  vCmap, vCount, vRecord, vPlatform, vEncoding, vSub, vFormat: Integer;
  vPriority, vBest, i: Integer;
begin
  // Prefer Unicode (3,1), then other Unicode tables, then Mac Roman (1,0)
  vCmap := TableOffset('cmap');
  vCount := U16(vCmap + 2);
  vBest := 99;
  for i := 0 to vCount - 1 do
  begin
    vRecord := vCmap + 4 + 8 * i;
    vPlatform := U16(vRecord);
    vEncoding := U16(vRecord + 2);
    vSub := vCmap + U32(vRecord + 4);
    vFormat := U16(vSub);
    if ((vFormat <> 0) and (vFormat <> 4)) then
    begin
      Continue;
    end;

    vPriority := 9;
    if ((vPlatform = 3) and (vEncoding = 1)) then
    begin
      vPriority := 1;
    end
    else if (vPlatform = 0) then
    begin
      vPriority := 2;
    end
    else if ((vPlatform = 1) and (vEncoding = 0)) then
    begin
      vPriority := 3;
    end;

    if (vPriority < vBest) then
    begin
      vBest := vPriority;
      FCmap := vSub;
      FCmapFormat := vFormat;
    end;
  end;

  if (FCmap < 0) then
  begin
    raise EFPDFTTFError.Create('No supported character map in font');
  end;
end;

function TFPDFTTFReader.CmapFormat4(ACode: Integer): Integer;
var
  vSegX2, vEndArr, vStartArr, vDeltaArr, vRangeArr: Integer;
  vEnd, vStart, vDelta, vRange, vAddr, vGlyph, i: Integer;
begin
  Result := 0;
  vSegX2 := U16(FCmap + 6);
  vEndArr := FCmap + 14;
  vStartArr := vEndArr + vSegX2 + 2;
  vDeltaArr := vStartArr + vSegX2;
  vRangeArr := vDeltaArr + vSegX2;

  for i := 0 to (vSegX2 div 2) - 1 do
  begin
    vEnd := U16(vEndArr + 2 * i);
    if (ACode <= vEnd) then
    begin
      vStart := U16(vStartArr + 2 * i);
      if (ACode < vStart) then
      begin
        Exit;
      end;

      vDelta := U16(vDeltaArr + 2 * i);
      vRange := U16(vRangeArr + 2 * i);
      if (vRange = 0) then
      begin
        vGlyph := (ACode + vDelta) and $FFFF;
      end
      else
      begin
        vAddr := vRangeArr + 2 * i + vRange + 2 * (ACode - vStart);
        vGlyph := U16(vAddr);
        if (vGlyph <> 0) then
        begin
          vGlyph := (vGlyph + vDelta) and $FFFF;
        end;
      end;
      Result := vGlyph;
      Exit;
    end;
  end;
end;

function TFPDFTTFReader.CmapFormat0(ACode: Integer): Integer;
begin
  Result := 0;
  if ((ACode >= 0) and (ACode <= 255)) then
  begin
    Result := U8(FCmap + 6 + ACode);
  end;
end;

function TFPDFTTFReader.GlyphForCode(ACode: Integer): Integer;
begin
  Result := 0;
  if (ACode < 0) then
  begin
    Exit;
  end;

  if (FCmapFormat = 0) then
  begin
    Result := CmapFormat0(ACode);
  end
  else
  begin
    Result := CmapFormat4(ACode);
  end;
end;

function TFPDFTTFReader.AdvanceOfGlyph(AGlyph: Integer): Integer;
var
  vIndex: Integer;
begin
  vIndex := AGlyph;
  if (vIndex >= FNumHMetrics) then
  begin
    vIndex := FNumHMetrics - 1;
  end;
  Result := U16(TableOffset('hmtx') + 4 * vIndex);
end;

function TFPDFTTFReader.NameFromPlatform(APlatform: Integer): String;
var
  vTable, vCount, vStrings, vRecord, vPlatform, vNameId, vLength, vStart, i, j: Integer;
  vCode: Integer;
begin
  Result := '';
  vTable := TableOffset('name');
  vCount := U16(vTable + 2);
  vStrings := vTable + U16(vTable + 4);
  for i := 0 to vCount - 1 do
  begin
    vRecord := vTable + 6 + 12 * i;
    vPlatform := U16(vRecord);
    vNameId := U16(vRecord + 6);
    if ((vPlatform <> APlatform) or (vNameId <> 6)) then
    begin
      Continue;
    end;

    // Windows names are UTF-16BE: keep the low byte of each character
    vLength := U16(vRecord + 8);
    vStart := vStrings + U16(vRecord + 10);
    j := 0;
    while (j < vLength) do
    begin
      if (APlatform = 3) then
      begin
        vCode := U8(vStart + j + 1);
        Inc(j, 2);
      end
      else
      begin
        vCode := U8(vStart + j);
        Inc(j);
      end;
      if IsNameChar(vCode) then
      begin
        Result := Result + Chr(vCode);
      end;
    end;

    if (Result <> '') then
    begin
      Break;
    end;
  end;
end;

function TFPDFTTFReader.PostScriptName: String;
begin
  Result := '';
  if HasTable('name') then
  begin
    Result := NameFromPlatform(3);
    if (Result = '') then
    begin
      Result := NameFromPlatform(1);
    end;
  end;
  if (Result = '') then
  begin
    Result := 'EmbeddedFont';
  end;
end;

function TFPDFTTFReader.ItalicAngle: Integer;
var
  vPost: Integer;
begin
  Result := 0;
  if HasTable('post') then
  begin
    vPost := TableOffset('post');
    Result := Integer(Round(S16(vPost + 4) + U16(vPost + 6) / 65536));
  end;
end;

function TFPDFTTFReader.IsFixedPitch: Boolean;
begin
  Result := False;
  if HasTable('post') then
  begin
    Result := (U32(TableOffset('post') + 12) <> 0);
  end;
end;

function TFPDFTTFReader.Weight: Integer;
begin
  Result := 400;
  if HasTable('OS/2') then
  begin
    Result := U16(TableOffset('OS/2') + 4);
  end;
end;

function TFPDFTTFReader.IsItalicFlag: Boolean;
begin
  Result := (ItalicAngle <> 0);
  if HasTable('OS/2') then
  begin
    Result := Result or ((U16(TableOffset('OS/2') + 62) and 1) <> 0);
  end;
end;

function TFPDFTTFReader.CapHeight: Integer;
var
  vOs2: Integer;
begin
  // Ascent is used when the table has no cap height (version < 2)
  Result := ScaleUnits(S16(TableOffset('hhea') + 4));
  if HasTable('OS/2') then
  begin
    vOs2 := TableOffset('OS/2');
    if (U16(vOs2) >= 2) then
    begin
      Result := ScaleUnits(S16(vOs2 + 88));
    end;
  end;
end;

function TFPDFTTFReader.BuildDescriptor: String;
var
  vHead, vHhea, vFlags: Integer;
  vStem: Integer;
begin
  vHead := TableOffset('head');
  vHhea := TableOffset('hhea');

  vFlags := 32;                        // non-symbolic: uses WinAnsi names
  if IsFixedPitch then
  begin
    vFlags := vFlags or 1;
  end;
  if IsItalicFlag then
  begin
    vFlags := vFlags or 64;
  end;

  vStem := 80;
  if (Weight >= 600) then
  begin
    vStem := 120;
  end;

  Result := '/Ascent ' + IntToStr(ScaleUnits(S16(vHhea + 4)))
    + ' /Descent ' + IntToStr(ScaleUnits(S16(vHhea + 6)))
    + ' /CapHeight ' + IntToStr(CapHeight)
    + ' /Flags ' + IntToStr(vFlags)
    + ' /FontBBox [' + IntToStr(ScaleUnits(S16(vHead + 36)))
    + ' ' + IntToStr(ScaleUnits(S16(vHead + 38)))
    + ' ' + IntToStr(ScaleUnits(S16(vHead + 40)))
    + ' ' + IntToStr(ScaleUnits(S16(vHead + 42))) + ']'
    + ' /ItalicAngle ' + IntToStr(ItalicAngle)
    + ' /StemV ' + IntToStr(vStem)
    + ' /MissingWidth ' + IntToStr(AdvanceOfGlyph(0));
end;

procedure TFPDFTTFReader.FillMetrics(var AInfo: TFPDFTTFInfo);
var
  i, vUnicode, vGlyph: Integer;
begin
  for i := 0 to 255 do
  begin
    vUnicode := CP1252CodeToUnicode(i);
    AInfo.Unicodes[i] := vUnicode;
    AInfo.Widths[i] := 0;
    if (vUnicode >= 0) then
    begin
      vGlyph := GlyphForCode(vUnicode);
      AInfo.Widths[i] := ScaleUnits(AdvanceOfGlyph(vGlyph));
    end;
  end;
end;

procedure TFPDFTTFReader.Read(out AInfo: TFPDFTTFInfo);
begin
  if (not HasTable('head')) or (not HasTable('hhea')) or
    (not HasTable('hmtx')) or (not HasTable('cmap')) then
  begin
    raise EFPDFTTFError.Create('Font file lacks required tables');
  end;

  FUnitsPerEm := U16(TableOffset('head') + 18);
  if (FUnitsPerEm <= 0) then
  begin
    raise EFPDFTTFError.Create('Invalid units per em');
  end;
  FNumHMetrics := U16(TableOffset('hhea') + 34);
  FindCmap;

  AInfo.PSName := PostScriptName;
  AInfo.Desc := BuildDescriptor;
  AInfo.FileData := FData;
  FillMetrics(AInfo);
end;

end.

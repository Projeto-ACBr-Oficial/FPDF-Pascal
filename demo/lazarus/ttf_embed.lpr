program ttf_embed;

{$mode delphi}{$H+}

{$APPTYPE CONSOLE}

uses
  Classes, SysUtils,
  fpdf;

var
  pdf: TFPDF;
begin
  if (ParamCount < 1) then
  begin
    WriteLn('Usage: ttf_embed <font.ttf> [bold-font.ttf]');
    Halt(1);
  end;

  pdf := TFPDF.Create();
  try
    pdf.SetCompression(False);
    pdf.AddFont('MyFont', '', ParamStr(1));
    if (ParamCount > 1) then
    begin
      pdf.AddFont('MyFont', 'B', ParamStr(2));
    end;

    pdf.AddPage();
    pdf.SetFont('MyFont', '', 16);
    pdf.Cell(0, 10, 'Hello World! The quick brown fox jumps over the lazy dog.');
    pdf.Ln(12);
    pdf.SetFont('MyFont', '', 12);
    pdf.Cell(0, 10, '0123456789 - embedded TrueType font');
    if (ParamCount > 1) then
    begin
      pdf.Ln(12);
      pdf.SetFont('MyFont', 'B', 12);
      pdf.Cell(0, 10, 'Bold: the quick brown fox jumps over the lazy dog.');
    end;

    pdf.SaveToFile(ExtractFilePath(ParamStr(0)) + PathDelim + 'ttf_embed-pas.pdf');
    WriteLn('PDF written: ', ExtractFilePath(ParamStr(0)) + PathDelim + 'ttf_embed-pas.pdf');
  finally
    pdf.Free;
  end;
end.

#!/usr/bin/env instantfpc

program Bin2Com;

{$mode objfpc}{$H+}
{$modeswitch advancedrecords}

uses
  Classes, SysUtils, CustApp;

type

  { TApplication }

  TApplication = class(TCustomApplication)
  public
    procedure WriteHelp; virtual;
    procedure DoRun; override;
  end;

var
  Application: TApplication;

{ TApplication }

procedure TApplication.WriteHelp;
begin
  WriteLn('Usage: ', ExeName, ' <bin file> [-o output]');
  WriteLn('Warning - not all files can be converted, some will not work.');
  WriteLn;
end;

procedure TApplication.DoRun;
var
  InFileNames: array of String;
  OutFileName, InFileName: String;
  InStream: TMemoryStream;
  OutStream: TFileStream = nil;
  I: Integer;
  StartPos, OutSize: Int64;
const
  ComFileHeader: TBytes = (
    $8C, $C8,       { mov ax, cs }
    $83, $C0, $20,  { add ax, byte +0x20 }
    $8E, $D8,       { mov ds, ax }
    $8E, $C0,       { mov es, ax }
    $8E, $D0,       { mov ss, ax }
    $BC, $FE, $FF,  { mov sp, 0xfffe }
    $50,            { push ax }
    $31, $C0,       { xor ax, ax }
    $50,            { push ax }
    $CB             { retf }
  );

  { $8C, $C0, $8E, $D8, $8E, $C0, $8E, $D0, $BC, $FE, $FF, $E9, $F2 }
begin
  inherited DoRun;

  if not CheckOptions('h::o::', 'output').IsEmpty or HasOption('h', 'help') then
  begin
    WriteHelp;
    Terminate;
    Exit;
  end;

  InFileNames := GetNonOptions('o::', ['output']);
  if Length(InFileNames) <> 1 then
  begin
    WriteHelp;
    Terminate;
    Exit;
  end;

  InFileName := InFileNames[0];

  if HasOption('o', 'output') then
    OutFileName := GetOptionValue('o', 'output')
  else
  begin
    OutFileName := ChangeFileExt(ExtractFileName(InFileNames[0]), '.com');
    if not OutFileName.EndsWith('.com') then
      OutFileName := OutFileName + '.com';
  end;

  try
    try
      InStream := TMemoryStream.Create;
      try
        InStream.LoadFromFile(InFileName);

        { A tape image may already be a COM program with a PSP prepended, its
          first bytes replaced by a stub that sets segments and does
          JMP FAR xxxx:0100 to a fixed load segment. Strip the PSP instead of
          wrapping it: the stub's absolute jump would leave our segment. }
        StartPos := 0;
        if (InStream.Size > $100)
          and (PByte(InStream.Memory)[$0D] = $EA)
          and (PWord(PByte(InStream.Memory) + $0E)^ = $0100)
          and (PByte(InStream.Memory)[$50] = $CD)
          and (PByte(InStream.Memory)[$51] = $21)
          and (PByte(InStream.Memory)[$52] = $CB) then
        begin
          StartPos := $100;
          Writeln(Format('PSP stub found (JMP FAR %.4x:0100) - stripping it',
            [PWord(PByte(InStream.Memory) + $10)^]));
        end;

        { Check for disk IO and DOS functions }
        InStream.Position := StartPos;
        while InStream.Position < InStream.Size do
          if (InStream.ReadByte = $CD) and (InStream.Position < InStream.Size) then
            case InStream.ReadByte of
              $13: Writeln('Warning - INT 13h disk I/O function');
              $21: Writeln('Warning - INT 21h DOS function');
            else;
            end;

        { COM file can be at most 64K minus PSP }
        if StartPos = 0 then OutSize := $100 + InStream.Size
        else OutSize := InStream.Size - StartPos;
        if OutSize > $FF00 then raise Exception.Create('File too large');

        Writeln('Writing ', OutFileName);
        OutStream := TFileStream.Create(OutFileName, fmCreate);

        { Write header }
        if StartPos = 0 then
        begin
          OutStream.WriteData(ComFileHeader, Length(ComFileHeader));
          for I := 1 to ($100 - Length(ComFileHeader)) do OutStream.WriteByte(0);
        end;

        { Copy contents }
        InStream.Position := StartPos;
        OutStream.CopyFrom(InStream, InStream.Size - StartPos);
      finally
        FreeAndNil(InStream);
      end;

    except
      on E: Exception do
        WriteLn('Error: ', E.Message);
    end;
  finally
    FreeAndNil(OutStream);
  end;

  Terminate;
end;

begin
  Application := TApplication.Create(Nil);
  Application.Initialize;
  Application.Run;
  FreeAndNil(Application)
end.

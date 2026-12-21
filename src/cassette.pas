unit Cassette;

{$mode ObjFPC}{$H+}
{$modeswitch AdvancedRecords}

interface

uses
  Classes, SysUtils, Math, fpwavformat, FPWavReader, FPWavWriter,
  Hardware;

type

  { TTapeFilter }

  { Prepares raw tape recordings for the zero-crossing detector: tracks and
    removes the DC level, which may drift, and boosts the short "0" pulses,
    which are weaker than "1"s on real tapes. The boost is symmetric in time,
    so it doesn't shift the edges, and a clean signal keeps its timing. }
  TTapeFilter = record
  private
    const
      LevelFrequency = 50; { Hz, cutoff of the DC level tracker }
      BoostSpan = 230E-6; { s, about a half-period of a "0" }
      BoostGain = 2;
      SmoothingSpan = 115E-6; { s, against the hiss brought up by the boost }
      MaxSpan = 64; { samples }
      HistorySize = 256; { power of 2, at least 3 * MaxSpan }
    var
      FPrimed: Boolean;
      FLevel, FLevelRate: Double;
      FBoostLength, FSmoothingLength: Integer;
      FHistory: array[0..HistorySize - 1] of Double;
      FPosition: Integer;
    function Average(ADelay: Integer): Double;
  public
    procedure Reset(ASampleRate: Integer);
    function Process(ASample: Double): Double;
    { DC level, i.e. the sample value of silence }
    property Level: Double read FLevel;
  end;

  { TCassetteDrive }

  TCassetteDrive = class(TComponent, IIOBusDevice)
  private
    const
      { Silence played after the end of the recording, s. It lets the filter
        output its last samples and ends a pulse that the file cuts off }
      RunOutTime = 0.01;
  private
    FIOBus: IIOBus;
    FTapeStream: TStream;
    FWavReader: TWavReader;
    FWavWriter: TWavWriter;
    FTapeIn, FTapeOut: Boolean;
    FLastSampleAge: Double;
    FFilter: TTapeFilter;
    FRunOutFrames: Integer;
    function GetLength: Double;
    function GetPosition: Double;
    function GetSampleRate: Integer;
    procedure SetPosition(AValue: Double);
  public
    State: (csStopped, csPlaying, csRecording);
    property SampleRate: Integer read GetSampleRate;
    property TapeOut: Boolean read FTapeOut write FTapeOut;
    property TapeIn: Boolean read FTapeIn;
    property Position: Double read GetPosition write SetPosition;
    property Length: Double read GetLength;
    constructor Create(AOwner: TComponent); reintroduce;
    destructor Destroy; override;
    procedure CreateTape;
    procedure LoadTape(ATapeStream: TStream);
    procedure Play;
    procedure Record_;
    procedure Stop;
    procedure Rewind;
    procedure Eject;
    procedure Tick(const ADeltaTime: Double);

    { IO bus device API }
    function GetIOBus: IIOBus;
    procedure SetIOBus(AValue: IIOBus);
    procedure WriteIOByte(AAddress: Word; AData: Byte);
    function ReadIOByte(AAddress: Word): Byte;
    property IOBus: IIOBus read GetIOBus write SetIOBus;
    function OnIORead(ADevice: IIOBusDevice; AAddress: Word; out AData: Byte): Boolean;
    procedure OnIOWrite(Sender: IIOBusDevice; AAddress: Word; AData: Byte);
  end;

implementation

{ TTapeFilter }

procedure TTapeFilter.Reset(ASampleRate: Integer);
begin
  Self := Default(TTapeFilter);
  if ASampleRate <= 0 then Exit;

  FLevelRate := 1 - Exp(-2 * Pi * LevelFrequency / ASampleRate);
  FBoostLength := EnsureRange(Round(BoostSpan * ASampleRate), 1, MaxSpan);
  FSmoothingLength := EnsureRange(
    Round(SmoothingSpan * ASampleRate), 1, MaxSpan);
end;

function TTapeFilter.Average(ADelay: Integer): Double;
var
  I: Integer;
begin
  Result := 0;
  for I := ADelay to ADelay + FSmoothingLength - 1 do
    Result := Result + FHistory[(FPosition - I) and (HistorySize - 1)];
  Result := Result / FSmoothingLength;
end;

function TTapeFilter.Process(ASample: Double): Double;
var
  Middle, Sides: Double;
begin
  { Start from the level of the first sample, so its offset is not a step }
  if not FPrimed then
  begin
    FLevel := ASample;
    FPrimed := True;
  end;
  FLevel := FLevel + FLevelRate * (ASample - FLevel);

  FPosition := (FPosition + 1) and (HistorySize - 1);
  FHistory[FPosition] := ASample - FLevel;

  { The output lags by BoostSpan, to look equally far in both directions }
  Middle := Average(FBoostLength);
  Sides := (Average(0) + Average(2 * FBoostLength)) / 2;
  Result := Middle + BoostGain * (Middle - Sides);
end;

{ TCassetteDrive }

procedure TCassetteDrive.LoadTape(ATapeStream: TStream);
begin
  FTapeStream := ATapeStream;
  FTapeStream.Seek(0, soBeginning);
  FWavReader.LoadFromStream(FTapeStream);
  FFilter.Reset(FWavReader.Fmt.SampleRate);
end;

procedure TCassetteDrive.Play;
begin
  if not Assigned(FTapeStream) then Exit;
  State := csPlaying;
  FLastSampleAge := 0;
  FRunOutFrames := 0;
end;

procedure TCassetteDrive.Record_;
begin
  if not Assigned(FTapeStream) then Exit;
  State := csRecording;
  FLastSampleAge := 0;
  FWavWriter := TWavWriter.Create;
  FWavWriter.StoreToStream(FTapeStream);

  FWavWriter.Fmt.SampleRate := 44100;
  FWavWriter.Fmt.BitsPerSample := 8;
  FWavWriter.Fmt.Channels := 1;
  FWavWriter.Fmt.BlockAlign := 1;
end;

procedure TCassetteDrive.Stop;
begin
  State := csStopped;
  FreeAndNil(FWavWriter);
end;

procedure TCassetteDrive.Rewind;
begin
  if not Assigned(FTapeStream) then Exit;
  FTapeStream.Seek(0, soBeginning);
end;

procedure TCassetteDrive.Eject;
begin
  FTapeStream := Nil;
end;

procedure TCassetteDrive.Tick(const ADeltaTime: Double);
var
  Buffer: array[1..4096] of Byte;
  FrameCount, FrameSize, ByteCount, ActualCount: Int64;
  Offset, Sample: Integer;
begin
  case State of
    csPlaying:
      begin
        { Advance by whole sample frames and carry the remainder over,
          so the playback rate matches the WAV rate for any machine clock }
        FLastSampleAge := FLastSampleAge + ADeltaTime;
        FrameCount := Trunc(FWavReader.Fmt.SampleRate * FLastSampleAge);
        if FrameCount = 0 then Exit;
        FLastSampleAge := FLastSampleAge - FrameCount / FWavReader.Fmt.SampleRate;

        FrameSize := Max(FWavReader.Fmt.BlockAlign,
          FWavReader.Fmt.Channels * FWavReader.Fmt.BitsPerSample div 8);
        FrameCount := Min(FrameCount, SizeOf(Buffer) div FrameSize);
        ByteCount := FrameCount * FrameSize;

        ActualCount := FWavReader.ReadBuf(Buffer, ByteCount);

        { Take the first channel of every whole frame read: the filter needs
          all of them, the tape input keeps the state after the last one }
        Offset := 1;
        while Offset + FrameSize - 1 <= ActualCount do
        begin
          case FWavReader.Fmt.BitsPerSample of
            8: Sample := Buffer[Offset] - 128; { assume unsigned 8-bit }
            16: { assume signed 16-bit }
              Sample := Int16(Buffer[Offset] or (Buffer[Offset + 1] shl 8));
          else
            raise Exception.CreateFmt(
              '%d-bit samples are not currently supported',
              [FWavReader.Fmt.BitsPerSample]);
          end;

          FTapeIn := FFilter.Process(Sample) > 0;
          Inc(Offset, FrameSize);
          Dec(FrameCount);
        end;

        { End of tape }
        while FrameCount > 0 do
        begin
          FTapeIn := FFilter.Process(FFilter.Level) > 0;
          Dec(FrameCount);
          Inc(FRunOutFrames);
        end;

        if FRunOutFrames > RunOutTime * FWavReader.Fmt.SampleRate then
        begin
          State := csStopped;
          FLastSampleAge := 0;
        end;
      end;

    csRecording:
      begin
        FLastSampleAge := FLastSampleAge + ADeltaTime;
        FrameCount := Trunc(FWavWriter.Fmt.SampleRate * FLastSampleAge);
        if FrameCount = 0 then Exit;
        FLastSampleAge := FLastSampleAge - FrameCount / FWavWriter.Fmt.SampleRate;

        { 8-bit mono: one byte per frame }
        FrameCount := Min(FrameCount, SizeOf(Buffer));
        FillByte(Buffer, FrameCount, IfThen(FTapeOut, 255, 0));
        FWavWriter.WriteBuf(Buffer, FrameCount);
      end;
  else;
  end;
end;

function TCassetteDrive.GetPosition: Double;
var
  Fmt: TWaveFormat;
begin
  if not Assigned(FTapeStream) then Exit(0);
  Fmt := FWavReader.Fmt;
  Result := FTapeStream.Position
    / (Fmt.SampleRate * Fmt.Channels * Fmt.BitsPerSample / 8);
end;

function TCassetteDrive.GetSampleRate: Integer;
begin
  case State of
    csPlaying: Result := FWavReader.Fmt.SampleRate;
    csRecording: Result := FWavWriter.Fmt.SampleRate;
  else
    Result := 0;
  end;
end;

procedure TCassetteDrive.SetPosition(AValue: Double);
var
  Fmt: TWaveFormat;
  OneSec: UInt32;
  Buffer: array[1..(512 * 1024)] of Byte;
  I: Integer;
begin
  if not Assigned(FTapeStream) then Exit;

  Fmt := FWavReader.Fmt;
  OneSec := Fmt.SampleRate * Fmt.Channels * Fmt.BitsPerSample div 8;

  FTapeStream.Seek(0, soBeginning);
  FreeAndNil(FWavReader);
  FWavReader := TWavReader.Create;
  FWavReader.LoadFromStream(FTapeStream);

  for I := 1 to Trunc(AValue) do
    FWavReader.ReadBuf(Buffer[1], OneSec);

  FFilter.Reset(Fmt.SampleRate);
end;

function TCassetteDrive.GetLength: Double;
var
  Fmt: TWaveFormat;
begin
  if not Assigned(FTapeStream) then Exit(0);
  Fmt := FWavReader.Fmt;
  Result := FTapeStream.Size
    / (Fmt.SampleRate * Fmt.Channels * Fmt.BitsPerSample / 8);
end;

constructor TCassetteDrive.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FWavReader := TWavReader.Create;
end;

destructor TCassetteDrive.Destroy;
begin
  FreeAndNil(FWavReader);
  inherited Destroy;
end;

procedure TCassetteDrive.CreateTape;
begin
  FTapeStream := TMemoryStream.Create;
end;

function TCassetteDrive.GetIOBus: IIOBus;
begin
  Result := FIOBus;
end;

procedure TCassetteDrive.SetIOBus(AValue: IIOBus);
begin
  FIOBus := AValue;
end;

procedure TCassetteDrive.WriteIOByte(AAddress: Word; AData: Byte);
begin

end;

function TCassetteDrive.ReadIOByte(AAddress: Word): Byte;
begin
  Result := 0;
end;

function TCassetteDrive.OnIORead(
  ADevice: IIOBusDevice; AAddress: Word; out AData: Byte): Boolean;
begin
  Result := False;
end;

procedure TCassetteDrive.OnIOWrite(
  Sender: IIOBusDevice; AAddress: Word; AData: Byte);
begin

end;

end.


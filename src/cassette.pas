unit Cassette;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Math, fpwavformat, FPWavReader, FPWavWriter,
  Hardware;

type

  { TCassetteDrive }

  TCassetteDrive = class(TComponent, IIOBusDevice)
  private
    FIOBus: IIOBus;
    FTapeStream: TStream;
    FWavReader: TWavReader;
    FWavWriter: TWavWriter;
    FTapeIn, FTapeOut: Boolean;
    FLastSampleAge: Double;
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

{ TCassetteDrive }

procedure TCassetteDrive.LoadTape(ATapeStream: TStream);
begin
  FTapeStream := ATapeStream;
  FTapeStream.Seek(0, soBeginning);
  FWavReader.LoadFromStream(FTapeStream);
end;

procedure TCassetteDrive.Play;
begin
  if not Assigned(FTapeStream) then Exit;
  State := csPlaying;
  FLastSampleAge := 0;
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
  Sample: Integer;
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
        if ActualCount < ByteCount then
        begin
          { End of tape }
          State := csStopped;
          FLastSampleAge := 0;
        end;

        { Take the first channel of the last whole frame read }
        ActualCount := ActualCount - ActualCount mod FrameSize;
        if ActualCount < FrameSize then Exit;
        ActualCount := ActualCount - FrameSize + 1;

        case FWavReader.fmt.BitsPerSample of
          8:
            begin
              Sample := Buffer[ActualCount];
              FTapeIn := Sample > 127; { assume unsigned 8-bit }
            end;

          16:
            begin
              Sample := Int16(Buffer[ActualCount] or (Buffer[ActualCount + 1] shl 8));
              FTapeIn := Sample > 0; { assume signed 16-bit }
            end;
        else
          raise Exception.CreateFmt(
            '%d-bit samples are not currently supported',
            [FWavReader.fmt.BitsPerSample]);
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


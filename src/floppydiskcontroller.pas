unit FloppyDiskController;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Math, System.IOUtils,
  Hardware, Cpu8088;

type

  TDiskGeometry = record
    Cylinders, Heads, Sectors, SectorSize: Integer;
  end;

  { TGenericDiskController }

  TGenericDiskController = class(TComponent, IMemoryBusDevice, IGenericDiskController)
  public
    const
      DefaultDiskGeometry: TDiskGeometry = (
        { 720 KB floppy, DS / QD }
        Cylinders: 80;
        Heads: 2;
        Sectors: 9;
        SectorSize: 512;
      );
  private
    FBuffer: array of Byte;
    FMemoryBus: IMemoryBus;
    FDiskGeometry: TDiskGeometry;
    FDiskStreams: specialize TArray<TSTream>;
    function ChsToLogical(Cylinder, Head, Sector: Integer): Integer;
    procedure SetDiskGeometry(AValue: TDiskGeometry);
    procedure Seek(ADriveNumber, ALogicalSector: Integer);
    function TryWriteSectorFromBuffer(ADriveNumber: Integer): Boolean;
    function TryReadSectorToBuffer(ADriveNumber: Integer): Boolean;
    procedure LoadBufferFromMemory(ASegment, AOffset: Word);
    procedure SaveBufferToMemory(ASegment, AOffset: Word);
    procedure EnsureDriveNumberIsValid(ADriveNumber: Integer);
    function VerifyChs(ACylinder, AHead, ASector: Integer): Boolean;
  public
    property DiskGeometry: TDiskGeometry read FDiskGeometry write SetDiskGeometry;
    constructor Create(AOwner: TComponent; DriveCount: Integer = 2); reintroduce;

    procedure InsertDisk(ADriveNumber: Integer; DiskStream: TStream);
    procedure EjectDisk(ADriveNumber: Integer);

    function Reset: Boolean;
    function ReadSectors(
      ADriveNumber, ACylinder, AHead, ASector, ASectorCount: Integer;
      ASegment, AOffset: Word): Boolean;

    function WriteSectors(
      ADriveNumber, ACylinder, AHead, ASector, ASectorCount: Integer;
      ASegment, AOffset: Word): Boolean;

    function GetMemoryBus: IMemoryBus;
    procedure SetMemoryBus(AValue: IMemoryBus);
    procedure WriteMemoryByte(AAddress: TPhysicalAddress; AData: Byte);
    function ReadMemoryByte(AAddress: TPhysicalAddress): Byte;
    property MemoryBus: IMemoryBus read GetMemoryBus write SetMemoryBus;
    function OnMemoryRead(Sender: IMemoryBusDevice; AAddress:
      TPhysicalAddress; out AData: Byte): Boolean;
    procedure OnMemoryWrite(Sender: IMemoryBusDevice; AAddress:
      TPhysicalAddress; AData: Byte);
  end;

  { TFloppyDiskController }

  TFloppyDiskController = class(TComponent, IIOBusDevice)
  private
    type
      TCommand = (
        cmdNone = 0, cmdSeek = $1C, cmdStep = $48, cmdUnknown = $68,
        cmdRead = $80, cmdWrite = $A0, cmdWrTrack = $F0
      );

      TControlRegister = bitpacked record
        DriveSelect0: 0..1;
        DriveSelect1: 0..1;
        MotorOn0: 0..1;
        MotorOn1: 0..1;
        HeadSelect: 0..1;
        DoubleDensity: 0..1;
        FdcReset: 0..1;
        Unused: 0..1;
      end;

      { TTransferBuffer }

      TTransferBuffer = class(TComponent)
      private
        function GetEOF: Boolean;
      public
        Data: TBytes;
        Index: Integer;
        constructor Create(AOwner: TComponent; ACapacity: Integer); reintroduce;
        procedure SetCapacity(ACapacity: Integer);
        property EOF: Boolean read GetEOF;
        procedure Push(AValue: Byte);
        function Pop: Byte;
      end;

      TFloppyDrive = class(TComponent)
      private
        const
          Geometry_2880K: TDiskGeometry = (
            Cylinders: 80;
            Heads: 2;
            Sectors: 36;
            SectorSize: 512;
          );

          Geometry_1440K: TDiskGeometry = (
            Cylinders: 80;
            Heads: 2;
            Sectors: 18;
            SectorSize: 512;
          );

          Geometry_1200K: TDiskGeometry = (
            Cylinders: 80;
            Heads: 2;
            Sectors: 15;
            SectorSize: 512;
          );

          Geometry_720K: TDiskGeometry = (
            Cylinders: 80;
            Heads: 2;
            Sectors: 9;
            SectorSize: 512;
          );

          Geometry_360K: TDiskGeometry = (
            Cylinders: 40;
            Heads: 2;
            Sectors: 9;
            SectorSize: 512;
          );

      private
        type
          TTrackWriterState = (twsGap, twsIdField, twsDataField);
      private
        FStream: TStream;
        FTransferBuffer: TTransferBuffer;
        FGeometry: TDiskGeometry;
        { Write Track (format) parser state }
        FTrackCylinder, FTrackHead: Integer;
        FTrackState: TTrackWriterState;
        FTrackSyncCount: Integer;
        FTrackIdField: array[0..3] of Byte; { C, H, R, N }
        FTrackIdIndex: Integer;
        FTrackIdValid: Boolean;
        function GetReady: Boolean;
        procedure ReadSector;
        procedure WriteSector;
      public
        property Ready: Boolean read GetReady;
        property TransferBuffer: TTransferBuffer read FTransferBuffer;
        property Geometry: TDiskGeometry read FGeometry;
        constructor Create(AOwner: TComponent); override;
        procedure BeginRead;
        procedure BeginWrite;
        function ReadByte: Byte;
        procedure WriteByte(AData: Byte);
        procedure BeginWriteTrack(const ACylinder, AHead: Integer);
        procedure WriteTrackByte(AData: Byte);
        procedure SeekCHS(const ACylinder, AHead, ASector: Integer);
        procedure SeekLBA(const ALBA: Integer);
        procedure InsertDisk(AStream: TStream);
        procedure EjectDisk;
      end;

    const
      ControlStatIOPort = $C0;
      CylinderIOPort = $C1;
      SectorIOPort = $C2;
      DataIOPort = $C3;
      IntrQIOPort = $C4;
      MotorIOPort = $C5;

      NumDrives = 2;

    procedure SetCurrentCommand(AValue: TCommand);
  private
    FIOBus: IIOBus;
    FCurrentCommand: TCommand;
    FCylinderRegister: Integer;
    FSectorRegister: Integer;
    FMotorRegister: Byte;
    FControlRegister: TControlRegister;
    FDrives: array[0..NumDrives] of TFloppyDrive;
    function GetCurrentDrive: TFloppyDrive;
    procedure Step;
    property CurrentCommand: TCommand read FCurrentCommand write SetCurrentCommand;
    procedure WriteControlStat(AData: Byte);
    function ReadControlStat: Byte;
  public
    constructor Create(AOwner: TComponent); override;
    property CurrentDrive: TFloppyDrive read GetCurrentDrive;
    procedure InsertDisk(ADrive: Integer; ADisk: TStream);
    procedure EjectDisk(ADrive: Integer);
    procedure Reset;

    function GetIOBus: IIOBus;
    procedure SetIOBus(AValue: IIOBus);
    procedure WriteIOByte(AAddress: Word; AData: Byte);
    function ReadIOByte(AAddress: Word): Byte;
    property IOBus: IIOBus read GetIOBus write SetIOBus;
    function OnIORead(ADevice: IIOBusDevice; AAddress: Word; out AData: Byte): Boolean;
    procedure OnIOWrite(Sender: IIOBusDevice; AAddress: Word; AData: Byte);
  end;

implementation

{ TGenericDiskController }

function TGenericDiskController.ChsToLogical(
  Cylinder, Head, Sector: Integer): Integer;
begin
  Result :=
    (Cylinder * (DiskGeometry.Heads * DiskGeometry.Sectors))
    + (Head * DiskGeometry.Sectors)
    + Sector - 1;
end;

procedure TGenericDiskController.SetDiskGeometry(AValue: TDiskGeometry);
begin
  FDiskGeometry := AValue;
  SetLength(FBuffer, DiskGeometry.SectorSize);
end;

procedure TGenericDiskController.Seek(ADriveNumber, ALogicalSector: Integer);
begin
  if not Assigned(FDiskStreams[ADriveNumber]) then Exit;

  FDiskStreams[ADriveNumber].Seek(
    ALogicalSector * (DiskGeometry.SectorSize), soBeginning);
end;

function TGenericDiskController.TryWriteSectorFromBuffer(
  ADriveNumber: Integer): Boolean;
var
  Disk: TStream;
begin
  Result := False;
  Disk := FDiskStreams[ADriveNumber];
  if not Assigned(Disk)
    or (Disk.Position > (Disk.Size - DiskGeometry.SectorSize)) then Exit;

  Disk.Write(FBuffer[0], DiskGeometry.SectorSize);
  Result := True;
end;

function TGenericDiskController.TryReadSectorToBuffer(
  ADriveNumber: Integer): Boolean;
var
  Disk: TStream;
begin
  Result := False;
  Disk := FDiskStreams[ADriveNumber];
  if not Assigned(Disk)
    or (Disk.Position > (Disk.Size - DiskGeometry.SectorSize)) then Exit;

  Disk.Read(FBuffer[0], DiskGeometry.SectorSize);
  Result := True;
end;

procedure TGenericDiskController.LoadBufferFromMemory(ASegment, AOffset: Word);
var
  I: Integer;
begin
  for I := 0 to High(FBuffer) do
    FMemoryBus.InvokeRead(Self,
      GetPhysicalAddress(ASegment, AOffset + I), FBuffer[I]);
end;

procedure TGenericDiskController.SaveBufferToMemory(ASegment, AOffset: Word);
var
  I: Integer;
begin
  for I := 0 to High(FBuffer) do
    FMemoryBus.InvokeWrite(Self,
      GetPhysicalAddress(ASegment, AOffset + I), FBuffer[I]);
end;

procedure TGenericDiskController.EnsureDriveNumberIsValid(ADriveNumber: Integer);
begin
  if not InRange(ADriveNumber, 0, High(FDiskStreams)) then
    raise Exception.CreateFmt('Invalid drive number: %d', [ADriveNumber]);
end;

function TGenericDiskController.VerifyChs(
  ACylinder, AHead, ASector: Integer): Boolean;
begin
  Result := InRange(ACylinder, 0, DiskGeometry.Cylinders - 1)
    and InRange(AHead, 0, DiskGeometry.Heads - 1)
    and InRange(ASector, 1, DiskGeometry.Sectors)
    and InRange(
      ChsToLogical(ACylinder, AHead, ASector),
      0,
      (DiskGeometry.Cylinders * DiskGeometry.Heads * DiskGeometry.Sectors) - 1);
end;

constructor TGenericDiskController.Create(
  AOwner: TComponent; DriveCount: Integer);
begin
  inherited Create(AOwner);
  SetLength(FDiskStreams, DriveCount);
  DiskGeometry := DefaultDiskGeometry;
end;

procedure TGenericDiskController.InsertDisk(
  ADriveNumber: Integer; DiskStream: TStream);
begin
  EnsureDriveNumberIsValid(ADriveNumber);
  FDiskStreams[ADriveNumber] := DiskStream;
end;

procedure TGenericDiskController.EjectDisk(ADriveNumber: Integer);
begin
  EnsureDriveNumberIsValid(ADriveNumber);
  FDiskStreams[ADriveNumber] := Nil;
end;

function TGenericDiskController.Reset: Boolean;
var
  DriveNumber: Integer;
begin
  if Length(FDiskStreams) = 0 then Exit(False);

  for DriveNumber := 0 to High(FDiskStreams) do Seek(DriveNumber, 0);
  Result := True;
end;

function TGenericDiskController.ReadSectors(
  ADriveNumber, ACylinder, AHead, ASector, ASectorCount: Integer;
  ASegment, AOffset: Word): Boolean;
var
  I: Integer;
  CurrentOffset: Word;
begin
  Result := False;
  EnsureDriveNumberIsValid(ADriveNumber);
  if not VerifyChs(ACylinder, AHead, ASector) then Exit;

  Seek(ADriveNumber, ChsToLogical(ACylinder, AHead, ASector));
  CurrentOffset := AOffset;

  for I := 1 to ASectorCount do
  begin
    if not TryReadSectorToBuffer(ADriveNumber) then Exit;
    SaveBufferToMemory(ASegment, CurrentOffset);
    Inc(CurrentOffset, DiskGeometry.SectorSize);
  end;

  Result := True;
end;

function TGenericDiskController.WriteSectors(
  ADriveNumber, ACylinder, AHead, ASector, ASectorCount:Integer;
  ASegment, AOffset: Word): Boolean;
var
  I: Integer;
  CurrentOffset: Word;
begin
  Result := False;
  EnsureDriveNumberIsValid(ADriveNumber);
  if not VerifyChs(ACylinder, AHead, ASector) then Exit;

  Seek(ADriveNumber, ChsToLogical(ACylinder, AHead, ASector));
  CurrentOffset := AOffset;

  for I := 1 to ASectorCount do
  begin
    LoadBufferFromMemory(ASegment, CurrentOffset);
    if not TryWriteSectorFromBuffer(ADriveNumber) then Exit;
    Inc(CurrentOffset, DiskGeometry.SectorSize);
  end;

  Result := True;
end;

function TGenericDiskController.GetMemoryBus: IMemoryBus;
begin
  Result := FMemoryBus;
end;

procedure TGenericDiskController.SetMemoryBus(AValue: IMemoryBus);
begin
  FMemoryBus := AValue;
end;

procedure TGenericDiskController.WriteMemoryByte(
  AAddress: TPhysicalAddress; AData: Byte);
begin

end;

function TGenericDiskController.ReadMemoryByte(AAddress: TPhysicalAddress): Byte;
begin
  Result := 0;
end;

function TGenericDiskController.OnMemoryRead(Sender: IMemoryBusDevice;
  AAddress: TPhysicalAddress; out AData: Byte): Boolean;
begin
  Result := False;
end;

procedure TGenericDiskController.OnMemoryWrite(Sender: IMemoryBusDevice;
  AAddress: TPhysicalAddress; AData: Byte);
begin

end;

{ TFloppyDiskController }

procedure TFloppyDiskController.SetCurrentCommand(AValue: TCommand);
begin
  if FCurrentCommand = AValue then Exit;
  FCurrentCommand := AValue;
end;

function TFloppyDiskController.GetCurrentDrive: TFloppyDrive;
begin
  if FControlRegister.DriveSelect0 = 1 then
    Result := FDrives[0]
  else if FControlRegister.DriveSelect1 = 1 then
    Result := FDrives[1]
  else
    Result := Nil;
end;

procedure TFloppyDiskController.Step;
begin
  Inc(FCylinderRegister);
  CurrentDrive.SeekCHS(FCylinderRegister, FControlRegister.HeadSelect, FSectorRegister);
end;

procedure TFloppyDiskController.WriteControlStat(AData: Byte);
begin
  CurrentCommand := TCommand(AData);

  case CurrentCommand of
    cmdSeek: begin end;

    cmdRead:
      if CurrentDrive.Ready then
      begin
        CurrentDrive.SeekCHS(FCylinderRegister, FControlRegister.HeadSelect, FSectorRegister);
        CurrentDrive.BeginRead;
      end;

    cmdWrite:
      if CurrentDrive.Ready then
      begin
        CurrentDrive.SeekCHS(FCylinderRegister, FControlRegister.HeadSelect, FSectorRegister);
        CurrentDrive.BeginWrite;
      end;

    cmdWrTrack:
      if CurrentDrive.Ready then
        CurrentDrive.BeginWriteTrack(
          FCylinderRegister, FControlRegister.HeadSelect);

    cmdStep:
      Step;
  end;
end;

function TFloppyDiskController.ReadControlStat: Byte;
begin
  Result := 0;

  case CurrentCommand of
    cmdRead, cmdWrite, cmdWrTrack:
      begin
        { Type II/III status: bit 2 is Lost Data, so it must stay clear.
          If timeout then set bit 2 }
      end;

    cmdStep:
      Result := 1;

  else
    Result.Bits[2] := Assigned(CurrentDrive) and CurrentDrive.Ready;
  end;
end;

constructor TFloppyDiskController.Create(AOwner: TComponent);
var
  I: Integer;
begin
  inherited Create(AOwner);

  for I := 0 to High(FDrives) do
    FDrives[I] := TFloppyDrive.Create(Self);
end;

procedure TFloppyDiskController.InsertDisk(ADrive: Integer; ADisk: TStream);
begin
  FDrives[ADrive].InsertDisk(ADisk);
end;

procedure TFloppyDiskController.EjectDisk(ADrive: Integer);
begin
  FDrives[ADrive].EjectDisk;
end;

procedure TFloppyDiskController.Reset;
begin
  if Assigned(CurrentDrive) then
    CurrentDrive.SeekCHS(0, 0, 1);
end;

function TFloppyDiskController.GetIOBus: IIOBus;
begin
  Result := FIOBus;
end;

procedure TFloppyDiskController.SetIOBus(AValue: IIOBus);
begin
  FIOBus := AValue;
end;

procedure TFloppyDiskController.WriteIOByte(AAddress: Word; AData: Byte);
begin

end;

function TFloppyDiskController.ReadIOByte(AAddress: Word): Byte;
begin

end;

function TFloppyDiskController.OnIORead(
  ADevice: IIOBusDevice; AAddress: Word; out AData: Byte): Boolean;
begin
  Result := False;

  case AAddress of
    ControlStatIOPort:
      begin
        AData := ReadControlStat;
        Result := True;
      end;

    CylinderIOPort:
      begin
        AData := FCylinderRegister;
        Result := True;
      end;

    SectorIOPort:
      begin
        AData := FSectorRegister;
        Result := True;
      end;

    DataIOPort:
      begin
        if CurrentCommand = cmdRead then
          AData := CurrentDrive.ReadByte;
        Result := True;
      end;

    IntrQIOPort:
      begin
        AData := 0;
        if CurrentCommand in [cmdRead, cmdWrite] then
          AData.Bits[0] := not CurrentDrive.TransferBuffer.EOF
        else if CurrentCommand = cmdWrTrack then
          AData.Bits[0] := True; { Busy until the status is read }
        Result := True;
      end;

    MotorIOPort:
      begin
        AData := FMotorRegister;
        Result := True;
      end;
  end;
end;

procedure TFloppyDiskController.OnIOWrite(
  Sender: IIOBusDevice; AAddress: Word; AData: Byte);
begin
  case AAddress of
    ControlStatIOPort: WriteControlStat(AData);

    CylinderIOPort: FCylinderRegister := AData;

    SectorIOPort: FSectorRegister := AData;

    DataIOPort:
      if CurrentCommand = cmdWrite then
        CurrentDrive.WriteByte(AData)
      else if (CurrentCommand = cmdWrTrack) and CurrentDrive.Ready then
        CurrentDrive.WriteTrackByte(AData);

    IntrQIOPort:
      begin
        FControlRegister := TControlRegister(AData);
        CurrentCommand := cmdNone;
        if FControlRegister.FdcReset = 1 then Reset;
      end;
  end;
end;

{ TFloppyDiskController.TTransferBuffer }

function TFloppyDiskController.TTransferBuffer.GetEOF: Boolean;
begin
  Result := Index > High(Data);
end;

constructor TFloppyDiskController.TTransferBuffer.Create(
  AOwner: TComponent; ACapacity: Integer);
begin
  inherited Create(AOwner);
  SetLength(Data, ACapacity);
end;

procedure TFloppyDiskController.TTransferBuffer.SetCapacity(ACapacity: Integer);
begin
  SetLength(Data, ACapacity);
end;

procedure TFloppyDiskController.TTransferBuffer.Push(AValue: Byte);
begin
  if EOF then Exit;
  Data[Index] := AValue;
  Inc(Index);
end;

function TFloppyDiskController.TTransferBuffer.Pop: Byte;
begin
  if EOF then Exit(0);
  Result := Data[Index];
  Inc(Index);
end;

procedure TFloppyDiskController.TFloppyDrive.EjectDisk;
begin
  FStream := Nil;
  FTransferBuffer.SetCapacity(0);
end;

function TFloppyDiskController.TFloppyDrive.GetReady: Boolean;
begin
  Result := Assigned(FStream);
end;

constructor TFloppyDiskController.TFloppyDrive.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FTransferBuffer := TTransferBuffer.Create(Self, 0);
  FStream := Nil;
end;

procedure TFloppyDiskController.TFloppyDrive.BeginRead;
begin
  ReadSector;
  FTransferBuffer.Index := 0;
end;

procedure TFloppyDiskController.TFloppyDrive.ReadSector;
begin
  FStream.Read(FTransferBuffer.Data[0], Geometry.SectorSize);
end;

procedure TFloppyDiskController.TFloppyDrive.WriteSector;
begin
  FStream.Write(FTransferBuffer.Data[0], Geometry.SectorSize);
end;

procedure TFloppyDiskController.TFloppyDrive.BeginWrite;
begin
  TransferBuffer.Index := 0;
end;

function TFloppyDiskController.TFloppyDrive.ReadByte: Byte;
begin
  if TransferBuffer.EOF then Exit($FF);
  Result := TransferBuffer.Pop;
end;

procedure TFloppyDiskController.TFloppyDrive.WriteByte(AData: Byte);
begin
  if TransferBuffer.EOF then Exit;
  TransferBuffer.Push(AData);
  if TransferBuffer.EOF then WriteSector;
end;

procedure TFloppyDiskController.TFloppyDrive.BeginWriteTrack(
  const ACylinder, AHead: Integer);
begin
  FTrackCylinder := ACylinder;
  FTrackHead := AHead;
  FTrackState := twsGap;
  FTrackSyncCount := 0;
  FTrackIdValid := False;
end;

{
  Write Track receives the raw MFM byte stream of a whole track, gaps included.
  Only the address marks matter for a sector image: F5 (written as sync A1)
  followed by FE starts an ID field (C, H, R, N), F5 followed by FB/F8 starts
  the data field of the last ID seen. The data field is stored in the image at
  the physical cylinder/head the head is on, sector R. Everything else
  (gaps, sync zeros, index mark, F7 = CRC) is dropped.
}
procedure TFloppyDiskController.TFloppyDrive.WriteTrackByte(AData: Byte);
var
  SectorSize: Integer;
begin
  case FTrackState of
    twsGap:
      if AData = $F5 then
        Inc(FTrackSyncCount)
      else
      begin
        if FTrackSyncCount > 0 then
          case AData of
            $FE:
              begin
                FTrackState := twsIdField;
                FTrackIdIndex := 0;
              end;

            $F8..$FB:
              if FTrackIdValid then
              begin
                SeekCHS(FTrackCylinder, FTrackHead, FTrackIdField[2]);
                FTransferBuffer.Index := 0;
                FTrackState := twsDataField;
              end;
          end;
        FTrackSyncCount := 0;
      end;

    twsIdField:
      begin
        FTrackIdField[FTrackIdIndex] := AData;
        Inc(FTrackIdIndex);
        if FTrackIdIndex > High(FTrackIdField) then
        begin
          SectorSize := 128 shl (FTrackIdField[3] and 3);
          FTrackIdValid := InRange(FTrackIdField[2], 1, Geometry.Sectors)
            and (SectorSize = Geometry.SectorSize)
            and InRange(FTrackCylinder, 0, Geometry.Cylinders - 1)
            and InRange(FTrackHead, 0, Geometry.Heads - 1);
          FTrackState := twsGap;
        end;
      end;

    twsDataField:
      begin
        { In MFM Write Track, F5/F6 are written as A1/C2 sync marks }
        case AData of
          $F5: AData := $A1;
          $F6: AData := $C2;
        end;
        FTransferBuffer.Push(AData);
        if FTransferBuffer.EOF then
        begin
          WriteSector;
          FTrackIdValid := False;
          FTrackState := twsGap;
        end;
      end;
  end;
end;

procedure TFloppyDiskController.TFloppyDrive.SeekCHS(const ACylinder, AHead,
  ASector: Integer);
var
  Cylinder, Sector, Head: Integer;
begin
  Cylinder := EnsureRange(ACylinder, 0, Geometry.Cylinders - 1);
  Head := EnsureRange(AHead, 0, Geometry.Heads - 1);
  Sector := EnsureRange(ASector, 1, Geometry.Sectors);

  SeekLBA(
    Cylinder * (Geometry.Heads * Geometry.Sectors)
    + (Head * Geometry.Sectors)
    + Sector - 1
  );
end;

procedure TFloppyDiskController.TFloppyDrive.SeekLBA(const ALBA: Integer);
begin
  if not Assigned(FStream) then Exit;
  FStream.Position := EnsureRange(ALBA * Geometry.SectorSize, 0, FStream.Size - 1);
end;

procedure TFloppyDiskController.TFloppyDrive.InsertDisk(AStream: TStream);
begin
  FStream := AStream;
  if not Assigned(FStream) then Exit;

  case (FStream.Size div 1024) of
    2880: FGeometry := Geometry_2880K;
    1440: FGeometry := Geometry_1440K;
    1200: FGeometry := Geometry_1200K;
     720: FGeometry := Geometry_720K;
  else
    FGeometry := Geometry_360K;
  end;

  FTransferBuffer.SetCapacity(Geometry.SectorSize);
end;

end.


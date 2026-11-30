unit Machine;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils,
  Cpu8088, VideoController, Hardware, Timer, Cassette,
  FloppyDiskController, XTIDEController;

type

  { TMachine }

  TMachine = class(TComponent)
  public
    type
      TExecutionMode = (emNormal, emStepByStep);
  private
    FCassetteDrive: TCassetteDrive;
    FCpu: TCpu8088;
    FExecutionMode: TExecutionMode;
    FFloppyDiskController: TFloppyDiskController;
    FInterruptController: IInterruptController;
    FIOBus: IIOBus;
    FMemoryBus: IMemoryBus;
    FTicks: QWord;
    FVideo: TVideoController;
    FTimer: TPit8253;
    FMemory: specialize TArray<IMemoryBusDevice>;
    FXTIDEController: TXTIDEController;
    procedure SetCassetteDrive(AValue: TCassetteDrive);
    procedure SetCpu(AValue: TCpu8088);
    procedure SetExecutionMode(AValue: TExecutionMode);
    procedure SetFloppyDiskController(AValue: TFloppyDiskController);
    procedure SetInterruptController(AValue: IInterruptController);
    procedure SetIOBus(AValue: IIOBus);
    procedure SetMemoryBus(AValue: IMemoryBus);
    procedure OnTimerOutputChange(ASender: TObject; AChannel: Integer; AValue: Boolean);
    procedure SetTicks(AValue: QWord);
    procedure SetXTIDEController(AValue: TXTIDEController);
  published
    property Ticks: QWord read FTicks write SetTicks;
    property ExecutionMode: TExecutionMode read FExecutionMode write SetExecutionMode;
    procedure Break_;
    procedure BreakOn(AAddress: TPhysicalAddress);
    procedure Resume;
    procedure Step;
    property Cpu: TCpu8088 read FCpu write SetCpu;
    property MemoryBus: IMemoryBus read FMemoryBus write SetMemoryBus;
    property IOBus: IIOBus read FIOBus write SetIOBus;
    property Video: TVideoController read FVideo write FVideo;
    property Timer: TPit8253 read FTimer write FTimer;
    property InterruptController: IInterruptController read FInterruptController write SetInterruptController;
    property CassetteDrive: TCassetteDrive read FCassetteDrive write SetCassetteDrive;
    property FloppyDiskController: TFloppyDiskController read FFloppyDiskController write SetFloppyDiskController;
    property XTIDEController: TXTIDEController read FXTIDEController write SetXTIDEController;
    procedure Tick;
    procedure Run(ATicks: Integer=1000);
    procedure Reset;
    procedure Initialize;
    procedure AddMemory(AMemory: IMemoryBusDevice);
  end;

implementation

{ TMachine }

procedure TMachine.SetCpu(AValue: TCpu8088);
begin
  if FCpu = AValue then Exit;
  FCpu := AValue;
end;

procedure TMachine.SetExecutionMode(AValue: TExecutionMode);
begin
  if FExecutionMode = AValue then Exit;
  FExecutionMode := AValue;
end;

procedure TMachine.SetFloppyDiskController(AValue: TFloppyDiskController);
begin
  if FFloppyDiskController = AValue then Exit;
  FFloppyDiskController := AValue;
end;

procedure TMachine.SetInterruptController(AValue: IInterruptController);
begin
  if FInterruptController = AValue then Exit;
  FInterruptController := AValue;
end;

procedure TMachine.SetCassetteDrive(AValue: TCassetteDrive);
begin
  if FCassetteDrive = AValue then Exit;
  FCassetteDrive := AValue;
end;

procedure TMachine.SetIOBus(AValue: IIOBus);
begin
  if FIOBus = AValue then Exit;
  FIOBus := AValue;
end;

procedure TMachine.SetMemoryBus(AValue: IMemoryBus);
begin
  if FMemoryBus = AValue then Exit;
  FMemoryBus := AValue;
end;

procedure TMachine.OnTimerOutputChange(
  ASender: TObject; AChannel: Integer; AValue: Boolean);
begin
  if not AValue then Exit;

  case AChannel of
    0: InterruptController.RaiseIrq(0);
    1: InterruptController.RaiseIrq(6);
  else;
  end;
end;

procedure TMachine.SetTicks(AValue: QWord);
begin
  if FTicks = AValue then Exit;
  FTicks := AValue;
end;

procedure TMachine.SetXTIDEController(AValue: TXTIDEController);
begin
  if FXTIDEController = AValue then Exit;
  FXTIDEController := AValue;
end;

procedure TMachine.Tick;
begin
  Inc(FTicks);

  if Assigned(InterruptController) then InterruptController.Tick;
  Cpu.Tick;
  if Assigned(Timer) then Timer.Tick;
  if Assigned(Video) then Video.Tick;

  case CassetteDrive.State of
    csPlaying: Timer.TapeIn := CassetteDrive.TapeIn;
    csRecording: CassetteDrive.TapeOut := Timer.TapeOut;
  else;
  end;
end;

procedure TMachine.Run(ATicks: Integer);
var
  I: Integer;
begin
  for I := 1 to ATicks do Tick;
end;

procedure TMachine.Step;
begin
  repeat
    Tick;
  until Cpu.WaitStates <= 0;
end;

procedure TMachine.Break_;
begin
  ExecutionMode := emStepByStep;
end;

procedure TMachine.Resume;
begin
  ExecutionMode := emNormal;
end;

procedure TMachine.BreakOn(AAddress: TPhysicalAddress);
begin
  while True do
  begin
    case Cpu.CurrentInstruction.Repeating of
      True:
        if GetPhysicalAddress(Cpu.CurrentInstruction.CS, Cpu.CurrentInstruction.IP) = AAddress then Break;

      False:
        if GetPhysicalAddress(Cpu.Registers.CS, Cpu.Registers.IP) = AAddress then Break;
    end;

    Step;
  end;
  Break_;
end;

procedure TMachine.Reset;
begin
  Ticks := 0;
  Cpu.Reset;
  Timer.Reset;
end;

procedure TMachine.Initialize;
var
  Errors: TStringList;
  MemoryBlock: IMemoryBusDevice;
begin
  Errors := TStringList.Create;
  Errors.Delimiter := ';';
  try
    if not Assigned(Cpu) then Errors.Add('No Cpu installed');
    if not Assigned(MemoryBus) then Errors.Add('No Memory Bus installed');
    if not Assigned(IOBus) then Errors.Add('No IO bus installed');
    if Errors.Count > 0 then
    begin
      raise Exception.CreateFmt(
        'Invalid confiruration: %s',
        [Errors.DelimitedText]);
    end;
  finally
    FreeAndNil(Errors);
  end;

  IOBus.AttachDevice(Cpu);
  MemoryBus.AttachDevice(Cpu);

  if Assigned(InterruptController) then
  begin
    IOBus.AttachDevice(InterruptController);
    InterruptController.AttachCpu(Cpu);
  end;

  if Assigned(FVideo) then
  begin
    MemoryBus.AttachDevice(FVideo);
    IOBus.AttachDevice(FVideo);
  end;

  if Assigned(FTimer) then
  begin
    { Todo: wire through a i8255 }
    IOBus.AttachDevice(FTimer);

    if Assigned(InterruptController) then
      FTimer.OnChannelOutputChange := @OnTimerOutputChange;
  end;

  if Assigned(FCassetteDrive) then
    IOBus.AttachDevice(FCassetteDrive);

  if Assigned(FloppyDiskController) then
    IOBus.AttachDevice(FloppyDiskController);

  if Assigned(XTIDEController) then
    IOBus.AttachDevice(XTIDEController);

  for MemoryBlock in FMemory do
    MemoryBus.AttachDevice(MemoryBlock);

  Cpu.Reset;
end;

procedure TMachine.AddMemory(AMemory: IMemoryBusDevice);
begin
  Insert(AMemory, FMemory, Integer.MaxValue);
end;

end.


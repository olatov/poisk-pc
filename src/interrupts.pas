unit Interrupts;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Hardware;

type

  { TPic8259 }

  TPic8259 = class(TComponent, IInterruptController)
  private
    const
      CommandPort = $20;
      DataPort = $21;
      InputCount = 8;
    type
      { Which initialization command word the data port expects next }
      TInitStep = (isNone, isIcw2, isIcw3, isIcw4);
  private
    FIOBus: IIOBus;
    FIrr, FIsr, FImr: Byte;
    FInitStep: TInitStep;
    FSingleMode: Boolean;     { ICW1 SNGL: no ICW3 in the sequence }
    FIcw4Needed: Boolean;     { ICW1 IC4: ICW4 follows }
    FReadIsr: Boolean;        { OCW3 RR/RIS: command port reads ISR, else IRR }
    procedure WriteCommandPort(AData: Byte);
    procedure WriteDataPort(AData: Byte);
    procedure SetIrr(AValue: Byte);
    procedure SetIsr(AValue: Byte);
    procedure SetImr(AValue: Byte);
    procedure RaiseInterrupt(AIrq: Byte);
    procedure EndOfInterrupt;
    procedure EndOfInterrupt(AIrq: Byte);
  private
    FCpu: ICpu;
    FVectorBase: Byte;
    procedure SetCpu(AValue: ICpu);
    procedure SetVectorBase(AValue: Byte);
    property Imr: Byte read FImr write SetImr;
    property Isr: Byte read FIsr write SetIsr;
    property Irr: Byte read FIrr write SetIrr;
    property Cpu: ICpu read FCpu write SetCpu;
  public
    property VectorBase: Byte read FVectorBase write SetVectorBase;

    constructor Create(AOwner: TComponent; AVectorBase: Byte = 0); reintroduce;

    { Interrupt controller API }
    procedure AttachCpu(ACpu: ICpu);
    procedure RaiseIrq(AInput: Byte);
    procedure Tick;

    { IO bus device API }
    function GetIOBus: IIOBus;
    procedure SetIOBus(AValue: IIOBus);
    procedure WriteIOByte(AAddress: Word; AData: Byte);
    function ReadIOByte(AAddress: Word): Byte;
    property IOBus: IIOBus read GetIOBus write SetIOBus;
    function OnIORead(ADevice: IIOBusDevice; AAddress: Word; out AData: Byte): Boolean;
    procedure OnIOWrite(Sender: IIOBusDevice; AAddress: Word; AData: Byte);
  end;

  { TNmiTrigger }

  TNmiTrigger = class(TComponent, INmiTrigger)
  private
    FCpu: ICpu;
    procedure SetCpu(AValue: ICpu);
  private
    property Cpu: ICpu read FCpu write SetCpu;
  public
    procedure AttachCpu(ACpu: ICpu);
    procedure RaiseNmi;
  end;

implementation

{ TPic8259 }

procedure TPic8259.SetVectorBase(AValue: Byte);
begin
  if FVectorBase = AValue then Exit;
  FVectorBase := AValue;
end;

constructor TPic8259.Create(AOwner: TComponent; AVectorBase: Byte);
begin
  inherited Create(AOwner);
  VectorBase := AVectorBase;
end;

procedure TPic8259.AttachCpu(ACpu: ICpu);
begin
  Cpu := ACpu;
end;

procedure TPic8259.RaiseIrq(AInput: Byte);
begin
  if (AInput >= InputCount) or Imr.Bits[AInput] then Exit;
  Irr.SetBit(AInput);
end;

procedure TPic8259.Tick;
var
  Irq: Integer;
begin
  if (Irr = 0) or (Isr <> 0) then Exit;  { No interrupt pending, or already serving an interrupt }

  { Find the highest priority interrupt needs serving }
  for Irq := 0 to InputCount - 1 do
    { Found one - attempt raising on the CPU }
    if Irr.Bits[Irq] then
    begin
      RaiseInterrupt(Irq);
      Break;
    end;
  end;

procedure TPic8259.SetIrr(AValue: Byte);
begin
  if FIrr = AValue then Exit;
  FIrr := AValue;
end;

procedure TPic8259.SetIsr(AValue: Byte);
begin
  if FIsr = AValue then Exit;
  FIsr := AValue;
end;

procedure TPic8259.SetImr(AValue: Byte);
begin
  if FImr = AValue then Exit;
  FImr := AValue;
end;

procedure TPic8259.RaiseInterrupt(AIrq: Byte);
begin
  if not Assigned(Cpu) or (Isr <> 0) then Exit;

  if Cpu.RaiseHardwareInterrupt(AIrq + VectorBase) then
  begin
    Isr.SetBit(AIrq);
    Irr.ClearBit(AIrq);
  end;
end;

procedure TPic8259.EndOfInterrupt;
begin
  Isr := 0;
end;

procedure TPic8259.EndOfInterrupt(AIrq: Byte);
begin
  Isr.ClearBit(AIrq);
end;

procedure TPic8259.SetCpu(AValue: ICpu);
begin
  if FCpu = AValue then Exit;
  FCpu := AValue;
end;

function TPic8259.GetIOBus: IIOBus;
begin
  Result := FIOBus;
end;

procedure TPic8259.SetIOBus(AValue: IIOBus);
begin
  FIOBus := AValue;
end;

procedure TPic8259.WriteIOByte(AAddress: Word; AData: Byte);
begin

end;

function TPic8259.ReadIOByte(AAddress: Word): Byte;
begin

end;

function TPic8259.OnIORead(
  ADevice: IIOBusDevice; AAddress: Word; out AData: Byte): Boolean;
begin
  Result := True;
  case AAddress of
    { OCW3 selects which of IRR/ISR the command port returns }
    CommandPort:
      if FReadIsr then AData := Isr else AData := Irr;

    { The data port always returns IMR }
    DataPort:
      AData := Imr;
  else
    Result := False;
  end;
end;

procedure TPic8259.OnIOWrite(Sender: IIOBusDevice; AAddress: Word; AData: Byte);
begin
  case AAddress of
    CommandPort: WriteCommandPort(AData);
    DataPort: WriteDataPort(AData);
  end;
end;

procedure TPic8259.WriteCommandPort(AData: Byte);
begin
  if AData.Bits[4] then
  begin
    { ICW1: starts initialization. Clears IMR and selects IRR for reading. }
    FSingleMode := AData.Bits[1];
    FIcw4Needed := AData.Bits[0];
    Imr := 0;
    FReadIsr := False;
    FInitStep := isIcw2;
  end
  else if AData.Bits[3] then
  begin
    { OCW3: RR (bit 1) = 1 changes the read selection, RIS (bit 0) picks it }
    if AData.Bits[1] then FReadIsr := AData.Bits[0];
  end
  else
    { OCW2: only the EOI forms are supported }
    case AData and $E0 of
      $20: EndOfInterrupt;                 { Non-specific EOI }
      $60: EndOfInterrupt(AData and $07);  { Specific EOI }
    end;
end;

procedure TPic8259.WriteDataPort(AData: Byte);
begin
  case FInitStep of
    isNone:
      { OCW1: interrupt mask }
      Imr := AData;

    isIcw2:
      begin
        { Vector base; the low 3 bits are ignored in 8086 mode }
        VectorBase := AData and $F8;
        if not FSingleMode then
          FInitStep := isIcw3
        else if FIcw4Needed then
          FInitStep := isIcw4
        else
          FInitStep := isNone;
      end;

    isIcw3:
      { Master/slave wiring - irrelevant with a single controller }
      if FIcw4Needed then
        FInitStep := isIcw4
      else
        FInitStep := isNone;

    isIcw4:
      { 8086 mode, auto-EOI, buffering - irrelevant for now }
      FInitStep := isNone;
  end;
end;

{ TNmiTrigger }

procedure TNmiTrigger.SetCpu(AValue: ICpu);
begin
  FCpu := AValue;
end;

procedure TNmiTrigger.AttachCpu(ACpu: ICpu);
begin
  Cpu := ACpu;
end;

procedure TNmiTrigger.RaiseNmi;
begin
  if Assigned(Cpu) then Cpu.RaiseNmi;
end;

end.


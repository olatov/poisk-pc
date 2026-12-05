unit VideoController;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Math, Hardware,
  Cpu8088, BoardRevision;

const
  { Colours are $AABBGGRR: R, G, B, A bytes in memory, as raylib's RGBA8 }
  CGABlack = $FF000000;
  CGABlue = $FFAA0000;
  CGAGreen = $FF00AA00;
  CGACyan = $FFAAAA00;
  CGARed = $FF0000AA;
  CGAMagenta = $FFAA00AA;
  CGABrown = $FF00AAAA; { Poisk has no "Brown correction" on the RGB output, assume Yellow }
  CGABrownCorrected = $FF0055AA; { What a CGA monitor shows for it }
  CGALightGray = $FFAAAAAA;
  CGADarkGray = $FF555555;
  CGABrightBlue = $FFFF5555;
  CGABrightGreen = $FF55FF55;
  CGABrightCyan = $FFFFFF55;
  CGABrightRed = $FF5555FF;
  CGABrightMagenta = $FFFF55FF;
  CGABrightYellow = $FF55FFFF;
  CGAWhite = $FFFFFFFF;

type
  TColor = UInt32;
  TVideoCols = 0..639;
  TVideoRows = 0..199;
  TScanLine = array[0..High(TVideoCols)] of TColor;
  TCGARegisters = array[0..$11] of Byte;

  { The monitor the RGBI output is connected to }
  TDisplayType = (
    dtRGBI,       { TTL RGBI monitor without brown correction: dark yellow }
    dtRGB,        { TV via SCART: intensity not connected, colours at full level }
    dtCGA,        { CGA monitor: dark yellow shown as brown }
    dtComposite   { Composite VIDEO output: gray levels }
  );

const
  CGAColors: array[0..15] of TColor = (
    CGABlack, CGABlue, CGAGreen, CGACyan,
    CGARed, CGAMagenta, CGABrown, CGALightGray,
    CGADarkGray, CGABrightBlue, CGABrightGreen, CGABrightCyan,
    CGABrightRed, CGABrightMagenta, CGABrightYellow, CGAWhite
  );

  { RGBI index (bit 0 R, 1 G, 2 B, 3 I) to colour, for each display type }
  DisplayColors: array[TDisplayType] of array[0..15] of TColor = (
    { dtRGBI }
    (
      CGABlack, CGARed, CGAGreen, CGABrown,
      CGABlue, CGAMagenta, CGACyan, CGALightGray,
      CGADarkGray, CGABrightRed, CGABrightGreen, CGABrightYellow,
      CGABrightBlue, CGABrightMagenta, CGABrightCyan, CGAWhite
    ),
    { dtRGB: I ignored, so 8-15 repeat 0-7 }
    (
      $EF000000, $FF0000EF, $EF00FF00, $EF00EFEF,
      $EFEF0000, $EFEF00EF, $EFEFEF00, $EFEFFEFF,
      $EF000000, $FF0000EF, $EF00FF00, $EF00EFEF,
      $EFEF0000, $EFEF00EF, $EFEFEF00, $EFEFFEFF
    ),
    { dtCGA: the monitor halves green for dark yellow }
    (
      CGABlack, CGARed, CGAGreen, CGABrownCorrected,
      CGABlue, CGAMagenta, CGACyan, CGALightGray,
      CGADarkGray, CGABrightRed, CGABrightGreen, CGABrightYellow,
      CGABrightBlue, CGABrightMagenta, CGABrightCyan, CGAWhite
    ),
    { dtComposite: VIDEO output levels of the rev. 1991 board (D82/VT2
      resistor-diode mixer), simulated from the schematic. Blue weighs as much
      as green (equal 3.6K pull-ups), red about half; intensity only brightens
      colours that are on, so dark gray is black. See docs/mainboard.md. }
    (
      $FF000000, $FF2E2E2E, $FF545454, $FF787878, $FF545454, $FF787878, $FF999999, $FFB8B8B8,
      $FF000000, $FF545454, $FF757575, $FFB3B3B3, $FF757575, $FFB3B3B3, $FFCCCCCC, $FFFFFFFF
    )
  );

  DisplayTypeNames: array[TDisplayType] of String = (
    'rgbi', 'rgb', 'cga', 'composite'
  );
  DisplayTypeTitles: array[TDisplayType] of String = (
    'RGBI', 'RGB (no intensity)', 'CGA', 'Composite'
  );

function TryStrToDisplayType(const S: String; out AType: TDisplayType): Boolean;

type
  TPalette = array[0..3] of TColor;

  { TVideoController }

  TVideoController = class(TComponent, IMemoryBusDevice, IIOBusDevice)
  public
    const
      StartAddress = $B8000;
      MemorySize = 1024 * 32;
      EndAddress = StartAddress + MemorySize - 1;
  private
    { The hardware has no text modes: BIOS text modes are 320/640 graphics
      on display bank 1, with COLEN/D7EN (port 6Ah) handling the 80-column
      colour flag. Port 68h bit 7 selects 640, bit 6 the bank. }
    const
      FrameLines = 352;
      { Frame line of the first visible row, after the vertical retrace at
        lines 0-15. The real vertical layout is unknown (no dump of the
        vertical PROM). 85 puts the half-frame timer split of jaba.com
        (Frogger, synced to the start of vertical retrace) on the grass
        between the river and the road, as on a CGA. }
      FirstVisibleLine = 85;
    procedure ActivateTrap(const AOffset: Word; const AData: Byte = 0);
  private
    FLatch: array[$28..$2A] of Byte;

    {
      0  BGColor
      1  BGColor
      2  BGColor
      3  NMI Disable
      4  Intensity
      5  Pal 0/1
      6  Display bank (0: B800, 1: BC00)
      7  Hires
    }

    FPort68Register: bitpacked record
      BackgroundColor: 0..%111;
      NmiDisable: 0..%1;
      Intensity: 0..%1;
      Pallette: 0..%1;
      DisplayBank: 0..%1;
      HiRes: 0..%1;
    end;

    { Port 6Ah output bits (PPI D31 port C upper half, rev. 1991 sheet).
      Bits 0-3 are keyboard column inputs, handled by the keyboard. }
    FPort6ARegister: bitpacked record
      Columns: 0..%1111;
      VideoEnable: 0..%1;  { VEN, PC4 - not modelled }
      Unused: 0..%1;
      ColorEnable: 0..%1;  { COLEN, PC6 - bit 7 of each byte selects the alternate hi-res colour }
      D7Enable: 0..%1;     { D7EN, PC7 - bit 7 of each byte is displayed as a pixel }
    end;
    { Port 68h as it was when the beam started each visible row, so that
      palette and background changes in the middle of a frame show up }
    FLinePort68: array[TVideoRows] of Byte;
    FRegisters: TCGARegisters;
    FSelectedRegister: Byte;
    function GetLineBackgroundColor(ANumber: TVideoRows): TColor;
    procedure SetRegisters(AValue: TCGARegisters);
    procedure SetSelectedRegister(AValue: Byte);
  private
    FMemory: array[0..(MemorySize - 1)] of Byte;
    FIOBus: IIOBus;
    FMemoryBus: IMemoryBus;
    FNmiTrigger: INmiTrigger;
    FDisplayType: TDisplayType;
    FRevision: TBoardRevision;
    FFrameTicks, FLineTicks: QWord;
    FLineDuration, FVertRetraceDuration, FHorizRetraceDuration: QWord;
    { Palette for every port 68h value, so that each row uses the one
      latched for it }
    FPalettes: array[Byte] of TPalette;
    procedure UpdatePalettes;
    procedure SetDisplayType(AValue: TDisplayType);
    procedure SetRevision(AValue: TBoardRevision);
    function GetCurrentPalette: TPalette;
    function GetBackgroundColor: TColor;
    function GetHorizRatrace: Boolean;
    function GetVertRetrace: Boolean;
    property Registers: TCGARegisters read FRegisters write SetRegisters;
    property SelectedRegister: Byte read FSelectedRegister write SetSelectedRegister;
  public
    property NmiTrigger: INmiTrigger read FNmiTrigger write FNmiTrigger;
    property DisplayType: TDisplayType read FDisplayType write SetDisplayType;
    { Selects the U50 palette PROM of the board revision }
    property Revision: TBoardRevision read FRevision write SetRevision;
    procedure RenderLine(ANumber: TVideoRows; out ALine: TScanLine);
    property BackgroundColor: TColor read GetBackgroundColor;
    property LineBackgroundColor[ANumber: TVideoRows]: TColor read GetLineBackgroundColor;

    constructor Create(AOwner: TComponent; AFrameDuration: QWord); reintroduce;
    procedure Tick;
    procedure BeginFrame;  { for synchronization }
    property VertRetrace: Boolean read GetVertRetrace;
    property HorizRetrace: Boolean read GetHorizRatrace;
    property CurrentPalette: TPalette read GetCurrentPalette;

    { Memory bus device API }
    function GetMemoryBus: IMemoryBus;
    procedure SetMemoryBus(AValue: IMemoryBus);
    procedure WriteMemoryByte(AAddress: TPhysicalAddress; AData: Byte);
    function ReadMemoryByte(AAddress: TPhysicalAddress): Byte;
    property MemoryBus: IMemoryBus read GetMemoryBus write SetMemoryBus;
    function OnMemoryRead(Sender: IMemoryBusDevice; AAddress: TPhysicalAddress; out AData: Byte): Boolean;
    procedure OnMemoryWrite(Sender: IMemoryBusDevice; AAddress: TPhysicalAddress; AData: Byte);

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

{$I U50PROM.inc}

function TryStrToDisplayType(const S: String; out AType: TDisplayType): Boolean;
var
  T: TDisplayType;
begin
  for T := Low(TDisplayType) to High(TDisplayType) do
    if SameText(S, DisplayTypeNames[T]) then
    begin
      AType := T;
      Exit(True);
    end;
  Result := False;
end;

{ TVideoController }

procedure TVideoController.SetRegisters(AValue: TCGARegisters);
begin
  FRegisters := AValue;
end;

procedure TVideoController.SetSelectedRegister(AValue: Byte);
begin
  if FSelectedRegister = AValue then Exit;
  FSelectedRegister := AValue;
end;

procedure TVideoController.ActivateTrap(
  const AOffset: Word; const AData: Byte = 0);
begin
  FLatch[$28] := Lo(AOffset);
  FLatch[$29] := Hi(AOffset);
  FLatch[$2A] := AData;
  if (FPort68Register.NmiDisable = 0) and Assigned(NmiTrigger) then
    NmiTrigger.RaiseNmi;
end;

procedure TVideoController.RenderLine(ANumber: TVideoRows; out ALine: TScanLine);
var
  I, J: Integer;
  Addr, LineSegment: Word;
  Data, Attr, P68: Byte;
  Palette: TPalette;
begin
  P68 := FLinePort68[ANumber];
  Palette := FPalettes[P68];
  LineSegment := ((P68 shr 6) and 1) shl 10;

  Addr := ((ANumber shr 1) * 80);
  if (Odd(ANumber)) then Inc(Addr, $2000);

  Addr := (Addr + ((FRegisters[$0C] shl 8) or FRegisters[$0D]) shl 1) and $3FFF;

  I := Low(ALine);
  while I <= High(ALine) do
  begin
    Data := FMemory[(LineSegment shl 4) + Addr];

    { D73 holds bit 7 of the byte for all its pixels; D1C gates it with COLEN }
    Attr := (Data shr 7) and FPort6ARegister.ColorEnable;

    { D1A/D1B: bit 7 reaches the pixel shifter only when D7EN is set }
    if FPort6ARegister.D7Enable = 0 then Data.Bits[7] := False;

    if P68.Bits[7] then
      { Hi-res. Palette PROM: A1 = pixel, A0 = attribute (GetColor swaps the index bits) }
      for J := 7 downto 0 do
      begin
        ALine[I] := Palette[((Data shr J) and 1) or (Attr shl 1)];
        Inc(I);
      end
    else
      for J := 3 downto 0 do
      begin
        ALine[I] := Palette[(Data shr (J * 2)) and %11];
        ALine[I + 1] := ALine[I];
        Inc(I, 2);
      end;

    Inc(Addr);
  end;
end;

function TVideoController.GetVertRetrace: Boolean;
begin
  Result := FFrameTicks < FVertRetraceDuration;
end;

constructor TVideoController.Create(AOwner: TComponent; AFrameDuration: QWord);
begin
  inherited Create(AOwner);
  FRevision := DefaultBoardRevision;

  FLineDuration := AFrameDuration div FrameLines;
  FVertRetraceDuration := FLineDuration * 16;
  FHorizRetraceDuration := (FLineDuration div 5);

  { Until the BIOS programs the PPI, port C is an input and the TTL inputs
    of D1 float high, i.e. COLEN = D7EN = 1 }
  Byte(FPort6ARegister) := $C0;

  UpdatePalettes;
end;

procedure TVideoController.Tick;
var
  Row: Int64;
begin
  Inc(FFrameTicks);
  Inc(FLineTicks);
  if FLineTicks >= FLineDuration then
  begin
    FLineTicks := 0;

    { The beam starts a new line: latch the palette for it }
    Row := Int64(FFrameTicks div FLineDuration) - FirstVisibleLine;
    if InRange(Row, Low(TVideoRows), High(TVideoRows)) then
      FLinePort68[Row] := Byte(FPort68Register);
  end;
end;

procedure TVideoController.BeginFrame;
begin
  FFrameTicks := 0;
  FLineTicks := 0;
end;

function TVideoController.GetBackgroundColor: TColor;
begin
  { Pixel value 0 always maps to the background in the palette PROM }
  Result := CurrentPalette[0];
end;

procedure TVideoController.UpdatePalettes;
var
  ByteIndex: Byte = 0;
  Index, P68: Byte;
  I: Integer;
begin
  for P68 := Low(FPalettes) to High(FPalettes) do
  begin
    ByteIndex.Bits[2] := P68.Bits[2];
    ByteIndex.Bits[3] := P68.Bits[1];
    ByteIndex.Bits[4] := P68.Bits[0];
    ByteIndex.Bits[5] := P68.Bits[7];
    ByteIndex.Bits[6] := P68.Bits[4];
    ByteIndex.Bits[7] := P68.Bits[5];

    for I := Low(TPalette) to High(TPalette) do
    begin
      ByteIndex.Bits[0] := I.Bits[1];
      ByteIndex.Bits[1] := I.Bits[0];

      case FRevision of
        br1989:
          Index := U50_PROM_Rev1989[ByteIndex] and $0F;
        br1991:
          { PROM outputs are active-low (PR/, PG/, PB/, PI/ on the rev. 1991 sheet) }
          Index := (not U50_PROM_Rev1991[ByteIndex]) and $0F;
      end;

      FPalettes[P68][I] := DisplayColors[FDisplayType][Index];
    end;
  end;
end;

procedure TVideoController.SetDisplayType(AValue: TDisplayType);
begin
  if FDisplayType = AValue then Exit;
  FDisplayType := AValue;
  UpdatePalettes;
end;

procedure TVideoController.SetRevision(AValue: TBoardRevision);
begin
  if FRevision = AValue then Exit;
  FRevision := AValue;
  UpdatePalettes;
end;

function TVideoController.GetCurrentPalette: TPalette;
begin
  Result := FPalettes[Byte(FPort68Register)];
end;

function TVideoController.GetLineBackgroundColor(ANumber: TVideoRows): TColor;
begin
  Result := FPalettes[FLinePort68[ANumber]][0];
end;

function TVideoController.GetHorizRatrace: Boolean;
begin
  Result := FLineTicks < FHorizRetraceDuration;
end;

function TVideoController.GetMemoryBus: IMemoryBus;
begin
  Result := FMemoryBus;
end;

procedure TVideoController.SetMemoryBus(AValue: IMemoryBus);
begin
  if FMemoryBus = AValue then Exit;
  FMemoryBus := AValue;
end;

procedure TVideoController.WriteMemoryByte(
  AAddress: TPhysicalAddress; AData: Byte);
begin

end;

function TVideoController.ReadMemoryByte(AAddress: TPhysicalAddress): Byte;
begin
  if not Assigned(MemoryBus) then Exit($FF);
  MemoryBus.InvokeRead(Self, AAddress, Result);
end;

function TVideoController.OnMemoryRead(Sender: IMemoryBusDevice;
  AAddress: TPhysicalAddress; out AData: Byte): Boolean;
begin
  Result := InRange(AAddress, StartAddress, EndAddress);
  if Result then AData := FMemory[AAddress - StartAddress];
end;

procedure TVideoController.OnMemoryWrite(Sender: IMemoryBusDevice;
  AAddress: TPhysicalAddress; AData: Byte);
var
  Offset: Word;
begin
  if InRange(AAddress, StartAddress, EndAddress) then
  begin
    { NMI trap }

    Offset := AAddress - StartAddress;
    FMemory[Offset] := AData;
    if Offset < $4000 then ActivateTrap(Offset);
  end;
end;

function TVideoController.GetIOBus: IIOBus;
begin
  Result := FIOBus;
end;

procedure TVideoController.SetIOBus(AValue: IIOBus);
begin
  FIOBus := AValue;
end;

procedure TVideoController.WriteIOByte(AAddress: Word; AData: Byte);
begin
  { n / a }
end;

function TVideoController.ReadIOByte(AAddress: Word): Byte;
begin
  Result := $FF;
end;

function TVideoController.OnIORead(
  ADevice: IIOBusDevice; AAddress: Word; out AData: Byte): Boolean;
begin
  case AAddress of
    $28..$2A:
      begin
        AData := FLatch[AAddress];
        Result := True;
      end;

    $68:
      begin
        AData := Byte(FPort68Register);
        Result := True;
      end;

    $6A:
      begin
        AData := Byte(FPort6ARegister);
        Result := True;
      end;

    $3D4..$3D5, $3D8..$3D9:
      begin
        ActivateTrap(Lo(AAddress) or $4000);
        AData := $FF;
        Result := True;
      end;

    $3DA:
      begin
        AData := 0;
        if (VertRetrace or HorizRetrace) then AData := AData or $01;
        if VertRetrace then AData := AData or $08;
        Result := True;
      end;

  else
    Result := False;
  end;
end;

procedure TVideoController.OnIOWrite(
  Sender: IIOBusDevice; AAddress: Word; AData: Byte);
begin
  case AAddress of
    $68: Move(AData, FPort68Register, 1);

    $6A: Move(AData, FPort6ARegister, 1);

    $3D4..$3D5, $3D8..$3D9:
      begin
        case AAddress of
          $3D4:
            SelectedRegister := EnsureRange(
              AData, Low(Registers), High(Registers));
          $3D5: FRegisters[SelectedRegister] := AData;
        else;
        end;
        ActivateTrap(Lo(AAddress) or $C000, AData);
      end;
  end;
end;

end.

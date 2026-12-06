program Poisk;

{$mode objfpc}{$H+}

{$R-}

uses
  {$IFDEF UNIX}
  CThreads,
  {$ENDIF}
  {$IfDef MSWINDOWS}
  Windows,
  {$EndIf}
  {$IfDef DARWIN}
  CocoaAll,
  {$endif}
  Classes, SysUtils, StrUtils, Math, StreamEx, BufStream, Generics.Collections,
  System.IOUtils, CustApp,
  RayLib, RayMath,
  Cpu8088, Memory, IO, Machine, VideoController,
  Interrupts, Hardware, Keyboard, BoardRevision, Dump, Timer, AppSettings, Cassette,
  FloppyDiskController, SpeakerSound, Debugger, XTIDEController;

const
  Version = '0.9';
  FPS = 50;

  DBG = False;

  RamAddress      = $00000;
  BiosAddress     = $FE000;
  CartAddress     = $C0000;
  FdcRomAddress   = $E0000;
  XTIDERomAddress = $E2000;

  DumpFile = '';
  DumpBios = False;

  DiskSectorSize = 512;

type

  { TSoundTrace: --sound-trace diagnostics. Logs every write to the PIT
    channel 2 and speaker ports with its machine tick, and the sound
    pipeline's underruns and overruns. }

  TSoundTrace = class(TComponent, IIOBusDevice)
  private
    FIOBus: IIOBus;
    FMachine: TMachine;
    FLog: TStream;
    FLastUnderruns, FLastOverruns: LongWord;
    procedure Line(const AText: String);
  public
    constructor Create(AOwner: TComponent; AMachine: TMachine;
      const AFileName: String); reintroduce;
    destructor Destroy; override;
    procedure EndFrame(ASound: TSpeakerSound);
    function GetIOBus: IIOBus;
    procedure SetIOBus(AValue: IIOBus);
    procedure WriteIOByte(AAddress: Word; AData: Byte);
    function ReadIOByte(AAddress: Word): Byte;
    function OnIORead(ADevice: IIOBusDevice; AAddress: Word; out AData: Byte): Boolean;
    procedure OnIOWrite(Sender: IIOBusDevice; AAddress: Word; AData: Byte);
  end;

  { TApplication }

  TApplication = class(TCustomApplication)
  private
    FDebugger: TWebDebugger;
    type
      TOsdText = class
        Text: String;
        Color: TColorB;
        Lifetime: Double; { In seconds }
      end;
      TOsdTextList = specialize TObjectList<TOsdText>;
    procedure SetDebugger(AValue: TWebDebugger);
  private
    FFont: TFont;
    FGfxShader: TShader;
    FPaused: Boolean;
    property Debugger: TWebDebugger read FDebugger write SetDebugger;
    procedure DumpMemory(AFileName: String; AMemoryBus: IMemoryBus;
      AAddress: TPhysicalAddress; ALength: Integer);
    procedure HandleReadFromTape;
    procedure HandleWriteToTape;
    function LoadFontFromResource(const AResourceName: String;
      const AFileType: String): TFont;
    function LoadFragmentShaderFromResource(const AResourceName: String): TShader;
    procedure OnBeforeExecution(ASender: TObject; AInstruction: TInstruction);
    procedure SetPaused(AValue: Boolean);
  public
    type
      TKeyboardMap = specialize TDictionary<TKeyboard.TKey, specialize TArray<RayLib.TKeyboardKey>>;

      { TConfiguration }

      TConfiguration = record
        RamSize: Integer;
        { On-board RAM (KB), shared with the video controller }
        OnboardRamSize: Integer;
        Revision: TBoardRevision;
        BiosRom, FdcRom, HdcRom: TBytes;
        Tape: TStream;
        Cartridge: TBytes;
        FloppyDiskA, FloppyDiskB: TStream;
        HardDiskMaster, HardDiskSlave: TStream;
      end;
  public
    FTarget: TRenderTexture;
    FFrame: array[TVideoRows] of TScanLine;
    FFrameTexture: TTexture2D;
    FLogWriter: TStreamWriter;
    FDumpStream: TStream;
    FDebug: Boolean;
    FStepBreakpoint: TPhysicalAddress;
    FFrames: UInt64;
    FWorkingFileName: String;
    FKeyboardMap: TKeyboardMap;
    FKeyboard: TKeyboard;
    FTapeStream: TStream;
    FFloppyDiskStreams: specialize TArray<TStream>;
    FComputer: TMachine;
    FSound: TSpeakerSound;
    FSoundTracePrefix: String;
    FSpeakerCutoff: Integer;
    FSoundTrace: TSoundTrace;
    FOsdTextItems: TOsdTextList;
    property Font: TFont read FFont write FFont;
    property GfxShader: TShader read FGfxShader write FGfxShader;
    property Computer: TMachine read FComputer write FComputer;
    property Paused: Boolean read FPaused write SetPaused;
    procedure RenderDisplay(AVideo: TVideoController);
    procedure RunMachine;
    procedure RenderOsd;
    procedure BuildKeyboardMap(ARevision: TBoardRevision);
    function HandleBootstrap(const Cpu: TCpu8088): Boolean;
    function HandleDiskIO: Boolean;
    procedure UpdateKeyboard(AKeyboard: TKeyboard);
    function BuildConfiguration: TConfiguration;
    function BuildMachine(Configuration: TConfiguration): TMachine;
    procedure ToggleFullscreen;
    procedure PrintOsd(AText: String; AColor: TColorB);
    procedure PrintOsd(AText: String);
    function InterruptHook(ASender: TObject; ANumber: Byte): Boolean;
    procedure OnAfterInstruction(ASender: TObject; AInstruction: TInstruction);
  protected
    procedure DoRun; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    procedure Initialize; override;
    procedure WriteHelp; virtual;
  end;

{$R poisk.rc}

{ TSoundTrace }

constructor TSoundTrace.Create(AOwner: TComponent; AMachine: TMachine;
  const AFileName: String);
begin
  inherited Create(AOwner);
  FMachine := AMachine;
  FLog := TBufferedFileStream.Create(AFileName, fmCreate);
  Line('tick CS:IP port <- value (ports 42h, 43h, 61h); machine clock '
    + IntToStr(FMachine.ClockSpeed) + ' Hz');
end;

destructor TSoundTrace.Destroy;
begin
  FreeAndNil(FLog);
  inherited Destroy;
end;

procedure TSoundTrace.Line(const AText: String);
var
  S: String;
begin
  S := AText + LineEnding;
  FLog.WriteBuffer(S[1], Length(S));
end;

procedure TSoundTrace.EndFrame(ASound: TSpeakerSound);
begin
  if (ASound.Underruns = FLastUnderruns) and (ASound.Overruns = FLastOverruns) then Exit;
  FLastUnderruns := ASound.Underruns;
  FLastOverruns := ASound.Overruns;
  Line(Format('%d sound: underruns %d, overruns %d, latency %.0f ms, rate %.4f',
    [FMachine.Ticks, ASound.Underruns, ASound.Overruns, ASound.LatencyMs, ASound.Ratio]));
end;

function TSoundTrace.GetIOBus: IIOBus;
begin
  Result := FIOBus;
end;

procedure TSoundTrace.SetIOBus(AValue: IIOBus);
begin
  FIOBus := AValue;
end;

procedure TSoundTrace.WriteIOByte(AAddress: Word; AData: Byte);
begin
end;

function TSoundTrace.ReadIOByte(AAddress: Word): Byte;
begin
  Result := 0;
end;

function TSoundTrace.OnIORead(ADevice: IIOBusDevice; AAddress: Word;
  out AData: Byte): Boolean;
begin
  AData := 0;
  Result := False;
end;

procedure TSoundTrace.OnIOWrite(Sender: IIOBusDevice; AAddress: Word; AData: Byte);
begin
  case AAddress of
    $42, $43, $61:
      Line(Format('%d %.4x:%.4x %.2x <- %.2x', [FMachine.Ticks,
        Integer(FMachine.Cpu.Registers.CS), Integer(FMachine.Cpu.Registers.IP),
        Integer(AAddress), Integer(AData)]));
  end;
end;

{ TApplication }

procedure TApplication.DoRun;
begin
  RunMachine;

  // stop program loop
  Terminate;
end;

function TApplication.BuildMachine(Configuration: TConfiguration): TMachine;
var
  BiosRomBlock, FdcRomBlock: TRomMemoryBlock;
  SystemRam, VideoRam: TRamMemoryBlock;
  CartRomBlock, XTIDERomBlock: TRomMemoryBlock;
  FdcRomStream, XTIDERomStream: TFileStream;
  VideoController: TVideoController;
  I, OnboardSize: Integer;
begin
  Result := TMachine.Create(Self);

  { Cpu }
  Result.Cpu := TCpu8088.Create(Result);

  { I/O }
  Result.IOBus := TIOBus.Create(Result);

  { Interrupt controller }
  Result.InterruptController := TPic8259.Create(Result, 8);

  { Timer }
  Result.Timer := TPit8253.Create(Result, Settings.Machine.ClockSpeed);

  { SystemRam / ROM }
  Result.MemoryBus := TMemoryBus.Create(Result);

  { System SystemRam = Total - 32 KB video }
  SystemRam := TRamMemoryBlock.Create(
    Result, 1024 * (Configuration.RamSize - 32), RamAddress);
  Result.AddMemory(SystemRam);

  { Video }
  VideoController := TVideoController.Create(
    Result, Settings.Machine.ClockSpeed div FPS);
  VideoController.Revision := Configuration.Revision;
  Result.Video := VideoController;

  { On-board DRAM is shared with the video controller, so CPU accesses to it
    are slowed down. Its top 32 KB is remapped to B800; the rest is at the
    bottom of the address space. RAM on expansion cards is not contended. }
  OnboardSize := Min(Configuration.OnboardRamSize, Configuration.RamSize);
  Result.MemoryBus.SetContended(
    RamAddress, RamAddress + 1024 * (OnboardSize - 32) - 1, True);
  Result.MemoryBus.SetContended(
    VideoController.StartAddress, VideoController.EndAddress, True);
  Result.ClockSpeed := Settings.Machine.ClockSpeed;
  Result.ContentionTStates := Settings.Machine.ContentionTStates;

  BiosRomBlock := TRomMemoryBlock.Create(Result, 1024 * 8, BiosAddress);
  BiosRomBlock.LoadBytes(Configuration.BiosRom);
  Result.AddMemory(BiosRomBlock);

  Result.Video.NmiTrigger := TNmiTrigger.Create(Result);
  Result.Video.NmiTrigger.AttachCpu(Result.Cpu);

  { Keyboard }
  FKeyboard := TKeyboard.Create(Result);
  FKeyboard.Revision := Configuration.Revision;
  Result.IOBus.AttachDevice(FKeyboard);

  { Cassette drive }
  Result.CassetteDrive := TCassetteDrive.Create(Result);
  if Assigned(Configuration.Tape) then
    FTapeStream := Configuration.Tape;

  { Cartridge ROM }
  if Assigned(Configuration.Cartridge) then
  begin
    CartRomBlock := TRomMemoryBlock.Create(
      Result, Length(Configuration.Cartridge), CartAddress);
    CartRomBlock.LoadBytes(Configuration.Cartridge);
    Result.AddMemory(CartRomBlock);
  end;

  { Floppy disk controller: also present with only a hard disk attached,
    as its ROM provides INT 13h }
  if Assigned(Configuration.FdcRom) then
  begin
    FdcRomBlock := TRomMemoryBlock.Create(Result, Length(Configuration.FdcRom), FdcRomAddress);
    FdcRomBlock.LoadBytes(Configuration.FdcRom);
    Result.AddMemory(FdcRomBlock);

    Result.FloppyDiskController := TFloppyDiskController.Create(Result);
    if Assigned(Configuration.FloppyDiskA) then
      Result.FloppyDiskController.InsertDisk(0, Configuration.FloppyDiskA);
    if Assigned(Configuration.FloppyDiskB) then
      Result.FloppyDiskController.InsertDisk(1, Configuration.FloppyDiskB);
  end;

  if Assigned(Configuration.HdcRom) then
  begin
    XTIDERomBlock := TRomMemoryBlock.Create(Result, Length(Configuration.HdcRom), XTIDERomAddress);
    XTIDERomBlock.LoadBytes(Configuration.HdcRom);
    Result.AddMemory(XTIDERomBlock);
    Result.XTIDEController := TXTIDEController.Create(Result);

    if Assigned(Configuration.HardDiskMaster) then
      Result.XTIDEController.AttachMasterDisk(Configuration.HardDiskMaster, True);

    if Assigned(Configuration.HardDiskSlave) then
      Result.XTIDEController.AttachSlaveDisk(Configuration.HardDiskSlave, True);
  end;

  Result.Initialize;
end;

procedure TApplication.ToggleFullscreen;
begin
  Settings.Window.FullScreen := not Settings.Window.FullScreen;

  if Settings.Window.FullScreen then
  begin
    ClearWindowState(FLAG_WINDOW_RESIZABLE);
    //HideCursor;
  end else
  begin
    SetWindowState(FLAG_WINDOW_RESIZABLE);
    //ShowCursor;
  end;

  Raylib.ToggleFullscreen;
end;

procedure TApplication.PrintOsd(AText: String; AColor: TColorB);
var
  Item: TOsdText;
begin
  Item := TOsdText.Create;
  Item.Text := AText;
  Item.Color := Fade(AColor, 0.5);
  Item.Lifetime := 4;

  FOsdTextItems.Add(Item);
  while FOsdTextItems.Count > 10 do
    FOsdTextItems.Remove(FOsdTextItems.First);
end;

procedure TApplication.PrintOsd(AText: String);
begin
  PrintOsd(AText, YELLOW);
end;

constructor TApplication.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);

  if Settings.Debugger.Enabled then
    Debugger := TWebDebugger.Create(Self, Settings.Debugger.Port);

  if not DumpFile.IsEmpty then
  begin
    FDumpStream := TWriteBufStream.Create(
      TFileStream.Create(DumpFile, fmCreate));
    TWriteBufStream(FDumpStream).SourceOwner := True;
  end;
end;

destructor TApplication.Destroy;
var
  DiskStream: TStream;
begin
  FreeAndNil(FComputer);

  FreeAndNil(FOsdTextItems);
  FreeAndNil(FLogWriter);
  FreeAndNil(FDumpStream);
  FreeAndNil(FTapeStream);

  for DiskStream in FFloppyDiskStreams do
    FreeAndNil(DiskStream);

  FreeAndNil(FKeyboardMap);

  inherited Destroy;
end;

procedure TApplication.Initialize;
var
  ErrorMsg, Value: String;
  ValueItems: array of String;
  Configuration: TConfiguration;
  Image: TImage;
begin
  inherited Initialize;

  // quick check parameters
  ErrorMsg := CheckOptions('h', [
    'help', 'model:', 'ramsize:', 'contention:', 'revision:',
    'bios-rom:', 'fdc-rom:', 'hdc-rom:',
    'tape:', 'cartridge:',
    'fda:', 'fdb:', 'hdmaster:', 'hdslave:',
    'turbo', 'window:', 'aspect', 'display:', 'no-texture-filter', 'no-scanlines',
    'sound-trace:', 'speaker-cutoff:'
  ]);
  if ErrorMsg <> '' then begin
    ShowException(Exception.Create(ErrorMsg));
    Terminate;
    Exit;
  end;

  // parse parameters
  if HasOption('h', 'help') then begin
    WriteHelp;
    Terminate;
    Exit;
  end;

  FOsdTextItems := TOsdTextList.Create;
  PrintOsd(Format('POISK v%s', [Version]));

  InitAudioDevice;

  if not Settings.Window.FullScreen then SetConfigFlags(FLAG_WINDOW_RESIZABLE);

  {$IfNDef darwin}
    SetConfigFlags(FLAG_WINDOW_HIGHDPI);
  {$EndIf}

  InitWindow(640, 400, PChar(Title));
  SetTargetFPS(FPS);
  SetExitKey(KEY_NULL);

  FTarget := LoadRenderTexture(640, 400);

  { The emulated frame, streamed to the GPU once per frame (RGBA8) }
  Image := GenImageColor(Length(FFrame[0]), Length(FFrame), BLACK);
  FFrameTexture := LoadTextureFromImage(Image);
  UnloadImage(Image);
  SetTextureFilter(FFrameTexture, TEXTURE_FILTER_POINT);

  SetTextureWrap(FTarget.Texture, TEXTURE_WRAP_CLAMP);

  if Settings.Video.TextureFilter then
    SetTextureFilter(FTarget.Texture, TEXTURE_FILTER_BILINEAR);

  GfxShader := LoadFragmentShaderFromResource('GFX_SHADER');

  Font := LoadFontFromResource('FONT', '.ttf');

  FKeyboardMap := TKeyboardMap.Create;

  Settings.Machine.Turbo := HasOption('turbo');
  FSoundTracePrefix := GetOptionValue('sound-trace');
  FSpeakerCutoff := StrToIntDef(GetOptionValue('speaker-cutoff'),
    TSpeakerSound.DefaultSpeakerCutoff);
  if HasOption('contention') then
    Settings.Machine.ContentionTStates := EnsureRange(
      StrToFloatDef(GetOptionValue('contention'),
        Settings.Machine.ContentionTStates, DefaultFormatSettings), 0, 100);
  if HasOption('display') and not TryStrToDisplayType(
    GetOptionValue('display'), Settings.Video.DisplayType) then
    raise Exception.CreateFmt(
      'Unknown display "%s" (expected rgbi, rgb, cga or composite)',
      [GetOptionValue('display')]);
  Settings.Video.ScanLines := not HasOption('no-scanlines');
  Settings.Video.TextureFilter := not HasOption('no-texture-filter');

  if HasOption('window') then
  begin
    Value := GetOptionValue('window');
    Settings.Window.FullScreen := Value.Equals('full', True);
    if not Settings.Window.FullScreen then
    begin
      ValueItems := Value.Split(['x'], TStringSplitOptions.ExcludeEmpty);
      if Length(ValueItems) = 2 then
      begin
        Settings.Window.Width := StrToIntDef(ValueItems[0], 720);
        Settings.Window.Height := StrToIntDef(ValueItems[1], 576);
      end;
    end;
  end else
  begin
    Settings.Window.FullScreen := False;
    Settings.Window.Width := 720;
    Settings.Window.Height := 576;
  end;

  if HasOption('aspect') then
    Settings.Window.AspectRatio := 4 / 3;

  SetWindowSize(Settings.Window.Width, Settings.Window.Height);

  Configuration := BuildConfiguration;
  BuildKeyboardMap(Configuration.Revision);
  Computer := BuildMachine(Configuration);
end;

procedure TApplication.RunMachine;
  function TapePositionAsText: String;
  begin
    Result := Format(
      '%d:%.2d / %d:%.2d',
      [
        Trunc(Computer.CassetteDrive.Position) div 60,
        Trunc(Computer.CassetteDrive.Position) mod 60,
        Trunc(Computer.CassetteDrive.Length) div 60,
        Trunc(Computer.CassetteDrive.Length) mod 60
      ]);
  end;

  procedure HandleEmulatorKeys;
  begin
    if IsKeyPressed(KEY_F1) then Computer.Reset;

    if IsKeyPressed(KEY_F5) then
      if Computer.CassetteDrive.State = csStopped then
        Computer.CassetteDrive.Play
      else
        Computer.CassetteDrive.Stop;

    if (IsKeyPressed(KEY_F6) or IsKeyPressedRepeat(KEY_F6)) then
    begin
      Computer.CassetteDrive.Position := Computer.CassetteDrive.Position - 10;
      PrintOsd('Tape: ' + TapePositionAsText);
    end;

    if (IsKeyPressed(KEY_F7) or IsKeyPressedRepeat(KEY_F7)) then
    begin
      Computer.CassetteDrive.Position := Computer.CassetteDrive.Position + 10;
      PrintOsd('Tape: ' + TapePositionAsText);
    end;

    if IsKeyPressed(KEY_F8) then
      PrintOsd('Tape: ' + TapePositionAsText);

    if IsKeyPressed(KEY_D) then
    begin
      if Settings.Video.DisplayType = High(TDisplayType) then
        Settings.Video.DisplayType := Low(TDisplayType)
      else
        Settings.Video.DisplayType := Succ(Settings.Video.DisplayType);
      PrintOsd('[Video] Display: ' + DisplayTypeTitles[Settings.Video.DisplayType]);
    end;
    if IsKeyPressed(KEY_S) then Settings.Video.ScanLines := not Settings.Video.ScanLines;
    if IsKeyPressed(KEY_A) then
      Settings.Window.AspectRatio := IfThen(IsZero(Settings.Window.AspectRatio), 4/3, 0);
    if IsKeyPressed(KEY_F) then ToggleFullscreen;

    if IsKeyPressed(KEY_T) then
    begin
      Settings.Machine.Turbo := not Settings.Machine.Turbo;
      PrintOsd('[POISK] Turbo '
        + BoolToStr(Settings.Machine.Turbo, 'on', 'off'));
    end;

    if IsKeyPressed(KEY_Y) then
    begin
      Settings.Video.TextureFilter := not Settings.Video.TextureFilter;
      SetTextureFilter(FTarget.Texture, specialize IfThen<TTextureFilter>(
        Settings.Video.TextureFilter, TEXTURE_FILTER_BILINEAR, TEXTURE_FILTER_POINT));
      PrintOsd('[Video] Texture filter '
        + BoolToStr(Settings.Video.TextureFilter, 'on', 'off'));
    end;

    if IsKeyPressed(KEY_P) then Paused := not Paused;

    if IsKeyPressed(KEY_NINE) or IsKeyPressedRepeat(KEY_NINE) then
    begin
      Settings.Audio.Volume := Settings.Audio.Volume - 0.05;
      SetMasterVolume(Settings.Audio.Volume);
      PrintOsd(Format('Vol: %d', [Round(Settings.Audio.Volume * 100)]));
    end;

    if IsKeyPressed(KEY_ZERO) or IsKeyPressedRepeat(KEY_ZERO) then
    begin
      Settings.Audio.Volume := Settings.Audio.Volume + 0.05;
      SetMasterVolume(Settings.Audio.Volume);
      PrintOsd(Format('Vol: %d', [Round(Settings.Audio.Volume * 100)]));
    end;

    if IsKeyPressed(KEY_M) then
    begin
      Settings.Audio.Mute := not Settings.Audio.Mute;
      FSound.Muted := Settings.Audio.Mute;
      PrintOsd(IfThen(Settings.Audio.Mute, 'Sound off', 'Sound on'));
    end;
  end;

const
  TapeFrequency = 8000;
  { CPU speed (instructions per second) during tape I/O, whatever the
    CpuSpeed and turbo settings. The BIOS waits for a tape edge with a
    100-iteration polling loop (F95A: in/and/cmp/loope): above ~850K
    instr/s it times out before the 474 us half-period of a 1-bit, and
    well below this speed it falls behind the 237 us half-period of a
    0-bit. 400K gives a ~1 ms timeout, close to a real 5 MHz Poisk. }
  TapeCpuSpeed = 400000;
var
  LinesLoc, I: Integer;
  LinesCount: Single = 400.0;
  PrevTicks: QWord = 0;
  ScanlinesEnabled, CyclesPerFrame: Integer;
  TargetRectangle: TRectangle;
  CyclesPerCassetteSample: Integer;
  TapeDelta: Double;
  FrameCpuSpeed, WaitStates, WaitRemainder, WaitAccumulator: Integer;
  ContentionTicks: Integer;
  ContentionActive: Boolean;
  FrameComplete, TapeAudio: Boolean;

  procedure UpdateOsd;
  var
    I: Integer;
  begin
    for I := (FOsdTextItems.Count - 1) downto 0 do
    begin
      FOsdTextItems[I].Lifetime := FOsdTextItems[I].Lifetime - GetFrameTime;
      if FOsdTextItems[I].Lifetime <= 0 then
        FOsdTextItems.Remove(FOsdTextItems[I]);
    end;
  end;

begin
  if Terminated then Exit;

  Computer.Cpu.InterruptHook := @InterruptHook;
  if FDebug then Computer.Cpu.OnAfterInstruction := @OnAfterInstruction;
  Computer.Cpu.OnBeforeExecution := @OnBeforeExecution;

  if Assigned(Debugger) then
  begin
    Debugger.Machine := Computer;
    Debugger.Start;
  end;

  LinesLoc := GetShaderLocation(GfxShader, 'lines');
  SetShaderValue(GfxShader, LinesLoc, @LinesCount, SHADER_UNIFORM_FLOAT);

  Title := 'Poisk';
  if not FWorkingFileName.IsEmpty then
  begin
    Title := Title + ' - ' + FWorkingFileName;
    if Assigned(FTapeStream) then
      Title := Title + Format(' [%s]', [TapePositionAsText]);
  end;

  SetWindowTitle(PChar(Title));

  { Sound }
  SetMasterVolume(Settings.Audio.Volume);
  FSound := TSpeakerSound.Create(Settings.Machine.ClockSpeed, FPS, FSpeakerCutoff);
  FSound.Muted := Settings.Audio.Mute;
  FSound.Open;

  if FSoundTracePrefix <> '' then
  begin
    FSound.StartCapture(FSoundTracePrefix + '.wav');
    FSoundTrace := TSoundTrace.Create(Self, Computer, FSoundTracePrefix + '.log');
    Computer.IOBus.AttachDevice(FSoundTrace);
  end;

  CyclesPerFrame := Settings.Machine.ClockSpeed div FPS;

  if Assigned(FTapeStream) then
    Computer.CassetteDrive.LoadTape(FTapeStream);

  CyclesPerCassetteSample := Max(1, Settings.Machine.ClockSpeed div TapeFrequency - 4);
  TapeDelta := CyclesPerCassetteSample / Settings.Machine.ClockSpeed;

  HideCursor;

  if Settings.Window.FullScreen then
  begin
    Sleep(200);
    Raylib.ToggleFullscreen;
  end;

  WaitAccumulator := 0;

  while not (WindowShouldClose or Terminated) do
  begin
    UpdateOsd;

    if not IsKeyDown(KEY_F11) then
      UpdateKeyboard(FKeyboard)
    else
    begin
      if IsKeyPressed(KEY_ESCAPE) then Break;
      HandleEmulatorKeys;
    end;

    Computer.Video.DisplayType := Settings.Video.DisplayType;
    ScanlinesEnabled := IfThen(Settings.Video.ScanLines, 1, 0);

    SetShaderValue(GfxShader,
      GetShaderLocation(GfxShader, 'enableScanlines'),
      @ScanlinesEnabled, SHADER_UNIFORM_INT);

    Inc(FFrames);

    PrevTicks := Computer.Cpu.Ticks;

    Computer.Video.BeginFrame;

    if Computer.CassetteDrive.State in [csPlaying, csRecording] then
    begin
      CyclesPerCassetteSample := Max(1,
        Settings.Machine.ClockSpeed div Computer.CassetteDrive.SampleRate);
      TapeDelta := CyclesPerCassetteSample / Settings.Machine.ClockSpeed;

      SetWindowTitle(PChar(
        Format('Poisk - %s [%s]',
        [
          FWorkingFileName,
          TapePositionAsText
        ])));
    end;

    { Tape signal replaces the speaker while the tape runs, as on a deck
      monitor, at a quarter of the level }
    TapeAudio := Computer.CassetteDrive.State in [csPlaying, csRecording];

    if Computer.CassetteDrive.State in [csPlaying, csRecording] then
      FrameCpuSpeed := Min(TapeCpuSpeed, Settings.Machine.ClockSpeed)
    else if Settings.Machine.Turbo then
      FrameCpuSpeed := Settings.Machine.ClockSpeed
    else
      FrameCpuSpeed := Settings.Machine.CpuSpeed;

    { Clock ticks per instruction: WaitStates, plus one more on a
      WaitRemainder/FrameCpuSpeed share of instructions, spread evenly }
    DivMod(Settings.Machine.ClockSpeed, FrameCpuSpeed, WaitStates, WaitRemainder);

    { Contention only slows down the CPU at its normal speed. The tape speed
      is calibrated without it, and turbo runs as fast as it can }
    ContentionActive := FrameCpuSpeed = Settings.Machine.CpuSpeed;
    if WaitAccumulator >= FrameCpuSpeed then WaitAccumulator := 0;

    FrameComplete := False;
    try
      for I := 0 to CyclesPerFrame - 1 do
      begin
        if Paused or (Computer.ExecutionMode <> emNormal) then Break;

        Computer.Tick;
        if Computer.Cpu.WaitStates <= 0 then
        begin
          { Always taken, so that accesses don't pile up while inactive }
          ContentionTicks := Computer.TakeContentionTicks;
          if not ContentionActive then ContentionTicks := 0;

          Inc(WaitAccumulator, WaitRemainder);
          if WaitAccumulator >= FrameCpuSpeed then
          begin
            Dec(WaitAccumulator, FrameCpuSpeed);
            Computer.Cpu.WaitStates := WaitStates + 1 + ContentionTicks;
          end else
            Computer.Cpu.WaitStates := WaitStates + ContentionTicks;
        end;

        if not TapeAudio then
          FSound.Tick(IfThen(Computer.Timer.Speaker.Output, TSpeakerSound.MaxLevel, 0))
        else if Computer.CassetteDrive.State = csPlaying then
          FSound.Tick(IfThen(Computer.CassetteDrive.TapeIn, TSpeakerSound.MaxLevel div 4, 0))
        else
          FSound.Tick(IfThen(Computer.CassetteDrive.TapeOut, TSpeakerSound.MaxLevel div 4, 0));

        if (Computer.CassetteDrive.State in [csPlaying, csRecording]) and
            ((Computer.Cpu.Ticks mod CyclesPerCassetteSample) = 0) then
          { Time to update the state of tape }
          Computer.CassetteDrive.Tick(TapeDelta);

        if I = CyclesPerFrame - 1 then FrameComplete := True;
      end;

    except
      on E: Exception do
        begin
          Writeln('*** ERROR: ', E.Message, ' ***');
          Writeln(Computer.Cpu.DumpCurrentInstruction);
          Break;
        end;
    end;

    FSound.EndFrame(FrameComplete);
    if Assigned(FSoundTrace) then FSoundTrace.EndFrame(FSound);

    BeginTextureMode(FTarget);
      RenderDisplay(Computer.Video);
      //DrawFPS(0, 380);
    EndTextureMode;

    BeginDrawing;
      ClearBackground(BLANK);

      TargetRectangle := RectangleCreate(0, 0, GetRenderWidth, GetRenderHeight);
      if not IsZero(Settings.Window.AspectRatio) then
      begin
        if (GetRenderHeight * Settings.Window.AspectRatio) < GetRenderWidth then
        begin
          TargetRectangle.Width := TargetRectangle.Height * Settings.Window.AspectRatio;
          TargetRectangle.X := (GetRenderWidth - TargetRectangle.width) * 0.5;
        end else
        begin
          TargetRectangle.Height := TargetRectangle.Width / Settings.Window.AspectRatio;
          TargetRectangle.Y := (GetRenderHeight - TargetRectangle.height) * 0.5;
        end;
      end;

      TargetRectangle.width := TargetRectangle.width / GetWindowScaleDPI.x;
      TargetRectangle.height := TargetRectangle.height / GetWindowScaleDPI.y;
      TargetRectangle.x := TargetRectangle.x / GetWindowScaleDPI.x;
      TargetRectangle.y := TargetRectangle.y / GetWindowScaleDPI.y;

      BeginShaderMode(GfxShader);

      DrawTexturePro(
        FTarget.texture,
        RectangleCreate(0, 0, FTarget.texture.width, -FTarget.texture.height),
        TargetRectangle,
        Vector2Zero, 0, WHITE);

      EndShaderMode;

      RenderOsd;

      {
      DrawTextEx(Font,
        PChar(Format('Audio: %.0f ms, rate %.4f, underruns %d',
          [FSound.LatencyMs, FSound.Ratio, FSound.Underruns])),
        Vector2Create(500, 0),
        24, 0, YELLOW);
      }

    EndDrawing;
  end;

  if Assigned(Debugger) then Debugger.Stop;

  if not Settings.Window.FullScreen then
  begin
    Settings.Window.Width := GetScreenWidth;
    Settings.Window.Height := GetScreenHeight;
  end;

  UnloadShader(GfxShader);
  UnloadRenderTexture(FTarget);
  UnloadTexture(FFrameTexture);
  UnloadFont(Font);

  CloseWindow;

  FSound.Close;
  if Assigned(FSoundTrace) then
    FSoundTrace.Line(Format('end: underruns %d, overruns %d, latency %.0f ms, rate %.4f',
      [FSound.Underruns, FSound.Overruns, FSound.LatencyMs, FSound.Ratio]));
  FreeAndNil(FSound);
  CloseAudioDevice;
end;

procedure TApplication.SetDebugger(AValue: TWebDebugger);
begin
  if FDebugger = AValue then Exit;
  FDebugger := AValue;
end;

procedure TApplication.DumpMemory(AFileName: String;
  AMemoryBus: IMemoryBus; AAddress: TPhysicalAddress; ALength: Integer);
var
  Data: Byte;
  Stream: TMemoryStream;
  I: TPhysicalAddress;
begin
  Stream := TMemoryStream.Create;
  for I := AAddress to AAddress + ALength do
  begin
    AMemoryBus.InvokeRead(Nil, I, Data);
    Stream.WriteByte(Data);
  end;
  Stream.SaveToFile(AFileName);
  Stream.Free;
end;

procedure TApplication.HandleReadFromTape;
begin
  FComputer.CassetteDrive.Play;
end;

procedure TApplication.HandleWriteToTape;
var
  FileName: String = '';
  Data: Byte;
  I: Integer;
begin
  if Computer.CassetteDrive.State <> csStopped then Exit;

  { Release current tape if any, new tape will be created }
  FreeAndNil(FTapeStream);

  { See if there's tape file header by checking the magic byte }
  Computer.MemoryBus.InvokeRead(Nil,
    GetPhysicalAddress(Computer.Cpu.Registers.ES, Computer.Cpu.Registers.BX),
    Data);

  if Data = $A5 then
  begin
    { Yes - read file name from the header }
    SetLength(FileName, 8);
    for I := 1 to 8 do
    begin
      Computer.MemoryBus.InvokeRead(Nil,
        GetPhysicalAddress(
          Computer.Cpu.Registers.ES,
          Computer.Cpu.Registers.BX + I),
        Data);
      FileName[I] := AnsiChar(Data);
    end;
    FileName := LowerCase(Trim(FileName));
  end else
    { No - use default one }
    FileName := 'tapeout';

  FileName := FileName + '.wav';
  FTapeStream := TFileStream.Create(FileName, fmCreate);
  Computer.CassetteDrive.LoadTape(FTapeStream);
  FComputer.CassetteDrive.Record_;
end;

function TApplication.HandleBootstrap(const Cpu: TCpu8088): Boolean;
var
  I: Integer;
begin
  Result := False;
  {
  if Assigned(FBinStream) then
  begin
    I := 0;
    while FBinStream.Position < FBinStream.Size do
    begin
      Cpu.MemoryBus.InvokeWrite(Cpu, $600 + I, FBinStream.ReadByte);
      Inc(I);
    end;
    FreeAndNil(FBinStream);

    Cpu.Registers.CS := $60;
    Cpu.Registers.DS := $60;
    Cpu.Registers.ES := $60;
    Cpu.Registers.SS := $60;
    Cpu.Registers.IP := $0;
    Cpu.Registers.SP := $FFFE;
    Result := True;
  end;
  }
end;

function TApplication.HandleDiskIO: Boolean;
var
  DriveNumber, Cylinder, Head, Sector, SectorCount: Integer;
const
  Verbose = True;
begin
  Result := False;

  if not Assigned(Computer.FloppyDiskController) then Exit;

  DriveNumber := Computer.Cpu.Registers.DL;
  Cylinder := Computer.Cpu.Registers.CH
    or ((Computer.Cpu.Registers.CL and $C0) shl 2);
  Head := Computer.Cpu.Registers.DH;
  Sector := Computer.Cpu.Registers.CL and $3F;
  SectorCount := Computer.Cpu.Registers.AL;

  if Verbose then
    Write(Format('[%.4x:%.4x] INT $13 (AH=$%.2X): ', [
      Computer.Cpu.Registers.CS,
      Computer.Cpu.Registers.IP,
      Computer.Cpu.Registers.AH
    ]));

  case Computer.Cpu.Registers.AH of
    $02:
      { Read sectors }
      begin
        if Verbose then
          Write(
            Format(
              'Drive $%.2x: READ %d sector(s) from ' +
              'CHS %d:%d:%d, load to %.4x:%.4x',
            [
              DriveNumber, SectorCount, Cylinder, Head, Sector,
              Computer.Cpu.Registers.ES, Computer.Cpu.Registers.BX
            ]));
      end;

    $03:
      begin
        { Disk write }
        if Verbose then
          Write(
            Format(
              'Drive $%.2x: WRITE %d sector(s) to ' +
              'CHS %d:%d:%d, load from %.4x:%.4x',
            [
              DriveNumber, SectorCount, Cylinder, Head, Sector,
              Computer.Cpu.Registers.ES, Computer.Cpu.Registers.BX
            ]));

      end;
  else;
  end;

  if Verbose then Writeln;
end;

procedure TApplication.RenderDisplay(AVideo: TVideoController);
var
  Row: TVideoRows;
begin
  for Row := Low(TVideoRows) to High(TVideoRows) do
    AVideo.RenderLine(Row, FFrame[Row]);

  UpdateTexture(FFrameTexture, @FFrame);

  { Point-sampled 2x vertical stretch: each emulated line covers two rows }
  DrawTexturePro(FFrameTexture,
    RectangleCreate(0, 0, FFrameTexture.Width, FFrameTexture.Height),
    RectangleCreate(0, 0, FTarget.Texture.Width, FTarget.Texture.Height),
    Vector2Zero, 0, WHITE);
end;

procedure TApplication.RenderOsd;
var
  I: Integer;
  Item: TOsdText;
begin
  for I := 0 to FOsdTextItems.Count - 1 do
  begin
    Item := FOsdTextItems[I];

    { DrawRectangle(0, I*40, 400, 40, ColorAlpha(BLACK, Min(Item.Lifetime / 3, 0.8))); }
    DrawTextEx(Font,
      PChar(Item.Text),
      Vector2Create(0, I * 40), 36, 0,
      ColorAlpha(Item.Color, Min(Item.Lifetime / 3, 1)));
  end;
end;

procedure TApplication.BuildKeyboardMap(ARevision: TBoardRevision);
begin
  with FKeyboardMap do
  begin
    Clear;

    { Keys shared by both layouts }
    Add(keyEnter, [KEY_ENTER, KEY_KP_ENTER]);
    Add(keySpace, [KEY_SPACE]);
    Add(keyEsc, [KEY_ESCAPE]);
    Add(keyBackspace, [KEY_BACKSPACE]);
    Add(keyTab, [KEY_TAB]);
    Add(keyLeftShift, [KEY_LEFT_SHIFT]);
    Add(keyLeftControl, [KEY_LEFT_CONTROL]);
    Add(keyF1, [KEY_F1]);
    Add(keyF2, [KEY_F2]);
    Add(keyF3, [KEY_F3]);
    Add(keyF4, [KEY_F4]);
    Add(keyF5, [KEY_F5]);
    Add(keyF6, [KEY_F6]);
    Add(keyF7, [KEY_F7]);
    Add(keyF8, [KEY_F8]);
    Add(keyF9, [KEY_F9]);
    Add(keyF10, [KEY_F10]);
    Add(keyA, [KEY_A]);
    Add(keyB, [KEY_B]);
    Add(keyC, [KEY_C]);
    Add(keyD, [KEY_D]);
    Add(keyE, [KEY_E]);
    Add(keyF, [KEY_F]);
    Add(keyG, [KEY_G]);
    Add(keyH, [KEY_H]);
    Add(keyI, [KEY_I]);
    Add(keyJ, [KEY_J]);
    Add(keyK, [KEY_K]);
    Add(keyL, [KEY_L]);
    Add(keyM, [KEY_M]);
    Add(keyN, [KEY_N]);
    Add(keyO, [KEY_O]);
    Add(keyP, [KEY_P]);
    Add(keyQ, [KEY_Q]);
    Add(keyR, [KEY_R]);
    Add(TKeyboard.TKey.keyS, [KEY_S]);
    Add(keyT, [KEY_T]);
    Add(keyU, [KEY_U]);
    Add(keyV, [KEY_V]);
    Add(keyW, [KEY_W]);
    Add(keyX, [KEY_X]);
    Add(keyY, [KEY_Y]);
    Add(keyZ, [KEY_Z]);
    Add(keyNumPad1, [KEY_KP_1, KEY_END]);
    Add(keyNumPad2, [KEY_KP_2, KEY_DOWN]);
    Add(keyNumPad3, [KEY_KP_3, KEY_PAGE_DOWN]);
    Add(keyNumPad4, [KEY_KP_4, KEY_LEFT]);
    Add(keyNumPad5, [KEY_KP_5]);
    Add(keyNumPad6, [KEY_KP_6, KEY_RIGHT]);
    Add(keyNumPad7, [KEY_KP_7, KEY_HOME]);
    Add(keyNumPad8, [KEY_KP_8, KEY_UP]);
    Add(keyNumPad9, [KEY_KP_9, KEY_PAGE_UP]);
    Add(keyNumPad0, [KEY_KP_0, KEY_INSERT]);
    Add(keyDecimal, [KEY_KP_DECIMAL, KEY_DELETE]);
    Add(keyNumLock, [KEY_NUM_LOCK]);
    Add(keyScrollLock, [KEY_SCROLL_LOCK]);

    case ARevision of
      br1991:
        begin
          Add(keyRightShift, [KEY_RIGHT_SHIFT, KEY_KP_ADD]);
          { РУС/ЛАТ }
          {$ifdef DARWIN}
            Add(keyRightControl, [KEY_RIGHT_SUPER]);
          {$else}
            Add(keyRightControl, [KEY_RIGHT_CONTROL]);
          {$endif}
          Add(keyLeftAlt, [KEY_LEFT_ALT]);
          Add(keyRightAlt, [KEY_RIGHT_ALT]);
          Add(keyD1, [KEY_ONE]);
          Add(keyD2, [KEY_TWO]);
          Add(keyD3, [KEY_THREE]);
          Add(keyD4, [KEY_FOUR]);
          Add(keyD5, [KEY_FIVE]);
          Add(keyD6, [KEY_SIX]);
          Add(keyD7, [KEY_SEVEN]);
          Add(keyD8, [KEY_EIGHT, KEY_KP_ADD]);
          Add(keyD9, [KEY_NINE]);
          Add(keyD0, [KEY_ZERO]);
          Add(keyPeriod, [KEY_PERIOD]);
          Add(keyComma, [KEY_COMMA]);
          Add(keyMinus, [KEY_MINUS, KEY_KP_SUBTRACT]);
          Add(keyEqual, [KEY_EQUAL, KEY_KP_ADD, KEY_KP_MULTIPLY, KEY_KP_DIVIDE]);
          Add(keyApostrophe, [KEY_APOSTROPHE]);
          Add(keyLeftBracket, [KEY_LEFT_BRACKET]);
          Add(keyRightBracket, [KEY_RIGHT_BRACKET]);
          Add(keyGrave, [KEY_GRAVE]);
          Add(keySlash, [KEY_SLASH]);
          Add(keySemiColon, [KEY_SEMICOLON]);
          Add(keyBackSlash, [KEY_BACKSLASH]);
          Add(keyPauseBreak, [KEY_PAUSE]);
        end;

      br1989:
        begin
          { Both Shift positions send LShift (2Ah) }
          Add(keyRightShift, [KEY_RIGHT_SHIFT]);
          Add(keyLeftAlt, [KEY_LEFT_ALT]);
          {$ifdef DARWIN}
            Add(keyRusLat, [KEY_RIGHT_SUPER]);
          {$else}
            Add(keyRusLat, [KEY_RIGHT_CONTROL]);
          {$endif}
          Add(keyShift2, [KEY_RIGHT_ALT]);
          Add(keyPrintScreen, [KEY_PRINT_SCREEN]);
          Add(keyNumPadPlus, [KEY_KP_ADD]);
          Add(keyNumPadMinus, [KEY_KP_SUBTRACT]);
          Add(keySlash, [KEY_KP_DIVIDE]);
          Add(keyBackSlash, [KEY_BACKSLASH]);

          { GOST top row: the host digit key gives the GOST key that
            carries that digit (on Shift), as in the Russian typewriter layout }
          Add(keyGostS4, [KEY_GRAVE]);        {  (  +  '  }
          Add(keyGostS7, [KEY_ONE]);          {  )  1  &  }
          Add(keyGostS6, [KEY_TWO]);          {  -  2  @  }
          Add(keyGostS8, [KEY_THREE]);        {  /  3  ^  }
          Add(keyGostS5, [KEY_FOUR]);         {  "  4     }
          Add(keyGostS9, [KEY_FIVE]);         {  :  5     }
          Add(keyGostS10, [KEY_SIX]);         {  ,  6  \  }
          Add(keyGostS2, [KEY_SEVEN]);        {  .  7  <  }
          Add(keyGostS3, [KEY_EIGHT]);        {  _  8  >  }
          Add(keyGostS12, [KEY_NINE]);        {  ?  9  |  }
          Add(keyGostS11, [KEY_ZERO]);        {  %  0  [  }
          Add(keyGostS15, [KEY_MINUS]);       {  !  =  ]  }
          Add(keyGostS13, [KEY_EQUAL]);       {  ;  $  `  }
          Add(keyGostS1, [KEY_KP_MULTIPLY]);  {  *  #  ~  }

          { Dedicated Cyrillic letters, at their PC ЙЦУКЕН positions }
          Add(keyCyrKha, [KEY_LEFT_BRACKET]);
          Add(keyCyrHardSign, [KEY_RIGHT_BRACKET]);
          Add(keyCyrZhe, [KEY_SEMICOLON]);
          Add(keyCyrE, [KEY_APOSTROPHE]);
          Add(keyCyrBe, [KEY_COMMA]);
          Add(keyCyrYu, [KEY_PERIOD]);
          Add(keyCyrYo, [KEY_SLASH]);
        end;
    end;
  end;
end;

procedure TApplication.UpdateKeyboard(AKeyboard: TKeyboard);
var
  Item: specialize TPair<TKeyboard.TKey, specialize TArray<RayLib.TKeyboardKey>>;
  RaylibKey: RayLib.TKeyboardKey;
begin
  for Item in FKeyboardMap do
  begin
    AKeyboard[Item.Key] := False;
    for RayLibKey in Item.Value do
      AKeyboard[Item.Key] := AKeyboard[Item.Key] or IsKeyDown(RayLibKey);
  end;
end;

function TApplication.BuildConfiguration: TConfiguration;

  { The ROM file given with --AOption, else ADefault from the rom folder of
    the current directory or of the executable }
  function LoadRom(const AOption, ADefault: String): TBytes;
  var
    Candidates: array of String;
    Path: String;
  begin
    if HasOption(AOption) then
      Exit(TFile.ReadAllBytes(GetOptionValue(AOption)));

    Candidates := [
      ConcatPaths(['rom', ADefault]),
      ConcatPaths([ExtractFilePath(ParamStr(0)), 'rom', ADefault])
    ];
    for Path in Candidates do
      if SysUtils.FileExists(Path) then
        Exit(TFile.ReadAllBytes(Path));

    raise Exception.CreateFmt(
      '%s not found (looked for %s and %s); give it with --%s=<file>',
      [ADefault, Candidates[0], Candidates[1], AOption]);
  end;

var
  HasHardDisk: Boolean;
begin
  { Defaults }
  Result.OnboardRamSize := 128;
  if HasOption('model') then
    case GetOptionValue('model') of
      '128': Result.OnboardRamSize := 128;
      '512': Result.OnboardRamSize := 512;
    else
      raise Exception.CreateFmt(
        'Unknown model "%s" (expected 128 or 512)',
        [GetOptionValue('model')]);
    end;
  Result.RamSize := Result.OnboardRamSize;
  Result.Revision := DefaultBoardRevision;
  Result.Tape := Nil;
  Result.FloppyDiskA := Nil;
  Result.FloppyDiskB := Nil;
  Result.HardDiskMaster := Nil;
  Result.HardDiskSlave := Nil;

  if HasOption('ramsize') then
    Result.RamSize := EnsureRange(
      StrToIntDef(GetOptionValue('ramsize'), Result.OnboardRamSize), 32, 640);

  if HasOption('revision') and
    not TryStrToBoardRevision(GetOptionValue('revision'), Result.Revision) then
    raise Exception.CreateFmt(
      'Unknown board revision "%s" (expected 1991 or 1989)',
      [GetOptionValue('revision')]);

  if HasOption('tape') then
    Result.Tape := TFileStream.Create(
      GetOptionValue('tape'), fmOpenRead or fmShareDenyWrite);

  if HasOption('cartridge') then
    Result.Cartridge := TFile.ReadAllBytes(GetOptionValue('cartridge'));

  if HasOption('fda') then
    Result.FloppyDiskA := TFileStream.Create(
      GetOptionValue('fda'), fmOpenReadWrite or fmShareDenyWrite);

  if HasOption('fdb') then
    Result.FloppyDiskB := TFileStream.Create(
      GetOptionValue('fdb'), fmOpenReadWrite or fmShareDenyWrite);

  if HasOption('hdmaster') then
    Result.HardDiskMaster := TFileStream.Create(
      GetOptionValue('hdmaster'), fmOpenReadWrite or fmShareDenyWrite);

  if HasOption('hdslave') then
    Result.HardDiskSlave := TFileStream.Create(
      GetOptionValue('hdslave'), fmOpenReadWrite or fmShareDenyWrite);

  { ROMs: the BIOS of the board revision, and controller ROMs only for the
    drives attached. Neither BIOS has INT 13h (it is an IRET stub): the FDC
    ROM installs it, and the XTIDE ROM chains to it for the floppy drives,
    so a hard disk needs the FDC ROM too. }
  Result.BiosRom := LoadRom(
    'bios-rom', 'bios-' + BoardRevisionNames[Result.Revision] + '.rom');

  HasHardDisk := Assigned(Result.HardDiskMaster) or Assigned(Result.HardDiskSlave);
  if HasHardDisk or Assigned(Result.FloppyDiskA) or Assigned(Result.FloppyDiskB) then
    Result.FdcRom := LoadRom('fdc-rom', 'fdc-b504.rom');
  if HasHardDisk then
    Result.HdcRom := LoadRom('hdc-rom', 'hdc-xtide.rom');
end;

function TApplication.InterruptHook(ASender: TObject; ANumber: Byte): Boolean;
var
  Cpu: TCpu8088 absolute ASender;
  I: Word;
  Data: Byte;
begin
  Result := False;
  case ANumber of
    $13:
      Result := HandleDiskIO;

    $15:
      begin
        case Cpu.Registers.AH of
          1: Computer.CassetteDrive.Stop;
          2: HandleReadFromTape;
          3: HandleWriteToTape;
        else;
        end;
      end;

    $19:
      try
        Result := HandleBootstrap(Cpu);
      except
        on E: Exception do
          PrintOsd('[BIN] ' + E.Message);
      end;
  end;
end;

procedure TApplication.OnBeforeExecution(ASender: TObject; AInstruction: TInstruction);
var
  Cpu: TCpu8088 absolute ASender;
  DumpFrame: Dump.TDumpFrame;
  Data: Byte;
  Crc: Word;
{$J+}
const
  InsRep: Boolean = False;
{$J-}
begin
  {
  if (AInstruction.DS = $1000) and (AInstruction.IP = $0) and (AInstruction.Code[0] = $AC) then
  begin
    DumpMemory('/tmp/run.dump', Computer.MemoryBus, 0, (256*1024)-1);
    Halt;
  end;
  }

  if not Assigned(FDumpStream) then Exit;
  if not DumpBios and (AInstruction.CS > $A000) then Exit;

  //if AInstruction.CS <> $0070 then Exit;

  if (AInstruction.Repeating) and InsRep then Exit;

  InsRep := AInstruction.Repeating;

  DumpFrame := BuildDumpFrame(Cpu, AInstruction.CS, AInstruction.IP);
  DumpFrame.CS := AInstruction.CS;
  DumpFrame.IP := AInstruction.IP;
  FDumpStream.Write(DumpFrame, SizeOf(DumpFrame));
end;

procedure TApplication.SetPaused(AValue: Boolean);
begin
  if FPaused = AValue then Exit;
  FPaused := AValue;
end;

procedure TApplication.OnAfterInstruction(ASender: TObject; AInstruction: TInstruction);
var
  Line: String;
  Data: Byte;
  Frame: TDumpFrame;
  Cpu: TCpu8088 absolute ASender;
begin
  WriteLn(Format('%.4x:%.4x | %s ',
    [
      AInstruction.CS, AInstruction.IP,
      TCpu8088(ASender).DumpCurrentInstruction
    ]));
end;

function TApplication.LoadFontFromResource(
  const AResourceName: String; const AFileType: String): TFont;
var
  Stream: TResourceStream;
begin
  Stream := TResourceStream.Create(HINSTANCE, AResourceName, RT_RCDATA);
  try
    Result := LoadFontFromMemory(
      PChar(AFileType), Stream.Memory, Stream.Size, 48, Nil, 0);
  finally
    FreeAndNil(Stream);
  end;
end;

function TApplication.LoadFragmentShaderFromResource(const AResourceName: String): TShader;
var
  Stream: TResourceStream;
  Content: String;
begin
  Stream := TResourceStream.Create(HINSTANCE, AResourceName, RT_RCDATA);
  try
    SetLength(Content, Stream.Size);
    Stream.Read(Content[1], Stream.Size);
    Result := LoadShaderFromMemory(Nil, PChar(Content));
  finally
    FreeAndNil(Stream);
  end;
end;

procedure TApplication.WriteHelp;
begin
  writeln('POISK Emulator v', Version);
  writeln('An emulator for the Poisk personal computer');
  writeln;
  writeln('Usage: ', ExeName, ' [options]');
  writeln;
  writeln('NOTE: The BIOS and controller ROMs are not included. Put them in rom/');
  writeln('      under their default names, or give their paths below.');
  writeln;
  writeln('Hardware Configuration:');
  writeln('  --model=<128|512>        128 or 512 KB on-board RAM,');
  writeln('                           shared with video (default: 128)');
  writeln('  --ramsize=<size>         Set RAM size in KB (32-640, default: on-board');
  writeln('                           size); RAM beyond on-board is an expansion');
  writeln('                           card, not slowed down by video');
  writeln('  --contention=<n>         CPU T-states lost per access to on-board RAM');
  writeln('                           (0 disables, default: ' + FloatToStr(DefaultContentionTStates) + ')');
  writeln('  --bios-rom=<file>        Load BIOS ROM file (default: rom/bios-<revision>.rom)');
  writeln('  --revision=<1991|1989>   Board and BIOS revision: keyboard layout and');
  writeln('                           palette PROM (default: 1991)');
  writeln('  --fdc-rom=<file>         Load FDC (Floppy Disk Controller) ROM, used with');
  writeln('                           any disk attached (default: rom/fdc-b504.rom)');
  writeln('  --hdc-rom=<file>         Load HDC (Hard Disk Controller) ROM, used with');
  writeln('                           a hard disk attached (default: rom/hdc-xtide.rom)');
  writeln('                           ROMs are looked up in rom/ of the current');
  writeln('                           directory, then next to the executable');
  writeln;
  writeln('Storage Devices:');
  writeln('  --cartridge=<file>       Load cartridge ROM image');
  writeln('  --fda=<file>             Mount floppy disk image as drive A:');
  writeln('                           (supports 360KB and 720KB formats)');
  writeln('  --fdb=<file>             Mount floppy disk image as drive B:');
  writeln('                           (supports 360KB and 720KB formats)');
  writeln('  --hdmaster=<file>        Mount hard disk image as master drive');
  writeln('                           (CHS geometry: 16 heads, 63 sectors/track)');
  writeln('                           (loads the HDC ROM and the FDC ROM, which');
  writeln('                           provides INT 13h)');
  writeln('  --hdslave=<file>         Mount hard disk image as slave drive');
  writeln('                           (CHS geometry: 16 heads, 63 sectors/track)');
  writeln('                           (loads the HDC ROM and the FDC ROM, which');
  writeln('                           provides INT 13h)');
  writeln('  --tape=<file>            Load cassette tape file (PCM WAV format)');
  writeln;
  writeln('Display Options:');
  writeln('  --window=<mode>          Window mode: "full" for fullscreen,');
  writeln('                           or "WIDTHxHEIGHT" (e.g., "720x576")');
  writeln('  --aspect                 Use 4:3 aspect ratio correction');
  writeln('  --display=<type>         Monitor: rgbi (default), rgb (no intensity, as a');
  writeln('                           TV via SCART), cga (brown) or composite (grayscale)');
  writeln('  --no-scanlines           Disable scanline effect (enabled by default)');
  writeln('  --no-texture-filter      Disable bilinear texture filtering (enabled by default)');
  writeln;
  writeln('Performance:');
  writeln('  --turbo                  Enable turbo mode (higher CPU speed)');
  writeln('  --speaker-cutoff=<Hz>    Speaker model low cutoff (default: 600). A small');
  writeln('                           speaker cannot reproduce bass; lower values keep');
  writeln('                           more of it, 20 is flat');
  writeln('  --sound-trace=<prefix>   Diagnostics: write the speaker sound to <prefix>.wav');
  writeln('                           and speaker port writes to <prefix>.log');
  writeln;
  writeln('Help:');
  writeln('  -h, --help               Show this help message');
  writeln;
  writeln('Examples:');
  writeln('  ', ExeName, ' --bios-rom=bios.rom --fdc-rom=fdc.rom --fda=disk.img');
  writeln('  ', ExeName, ' --bios-rom=bios.rom --ramsize=640 --turbo --aspect');
  writeln('  ', ExeName, ' --bios-rom=custom.rom --window=full');
  writeln;
end;

var
  Application: TApplication;

begin
  SetExceptionMask(GetExceptionMask + [exInvalidOp, exOverflow, exZeroDivide]);

  Application := TApplication.Create(Nil);
  Application.Title := 'Poisk';

  Application.Initialize;
  Application.Run;
  FreeAndNil(Application);
end.


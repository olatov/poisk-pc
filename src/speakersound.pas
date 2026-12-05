unit SpeakerSound;

{
  PC speaker sound: from machine clock ticks to the audio device.

  Emulation thread (producer), Tick(Level) once per machine clock:
    1. Band-limited step synthesis. The speaker is a square-wave source, so
       each level change is drawn as a band-limited step (a windowed sinc
       impulse, integrated) at its exact time between output samples, with
       the kernel interpolated between StepPhases phases. Nothing above
       ~20 kHz survives: ultrasonic carriers that programs use as "silence"
       (Digger runs 31-39 kHz) come out more than 80 dB down instead of
       folding back into the audible band. The cost is per edge, not per
       tick.
    2. Speaker model: 2nd-order high-pass at the speaker cutoff (default
       DefaultSpeakerCutoff; lower keeps more bass in low notes). A small speaker
       cone cannot follow slow changes; below its resonance its output
       falls 12 dB per octave. So the level the PIT rests at never matters,
       and a key click from a speaker at rest (port 61h bit 1 off) comes out
       a crisp burst centred on zero, as from one parked on an ultrasonic
       carrier, instead of riding a 1 ms low-frequency thump.
    3. Lock-free single-producer / single-consumer ring of 16-bit samples.

  Audio device thread (consumer), AudioCallback: copies samples out of the
  ring. When the ring runs dry it holds the last sample and fades it out,
  then waits until the ring has refilled to its target before it plays
  again, with a short fade-in. A starved stream goes quiet; it never chops.
  A faint dither noise is always added: many DACs (zero-detect mute) and
  S/PDIF receivers mute on exact digital silence and fade back in on the
  next sound, which swallows a short key click that follows a quiet spell.

  Clock drift: the emulator is paced by the frame timer and the device by
  its own crystal, and the two never agree exactly. EndFrame, once per video
  frame, runs a PI controller on the ring fill level and trims the rate at
  which samples are made (at most MaxRateAdjust, normally a fraction of a
  percent: no audible pitch change) so that the fill holds at its target.
  If the device still underruns while the emulator keeps pace, its period
  must be longer than expected, and the target grows by half a frame.
}

{$mode ObjFPC}{$H+}
{$R-}{$Q-}

interface

uses
  Classes, SysUtils, Math, BufStream, RayLib;

type

  { TSpeakerSound }

  TSpeakerSound = class
  public
    const
      SampleRate = 44100;
      { Tick levels: 0 is the speaker at rest, MaxLevel full deflection }
      MaxLevel = 255;
      DefaultSpeakerCutoff = 600; { Hz, chosen by ear against the real board }
  private
    const
      { Step kernel: Blackman-windowed sinc, -6 dB at 20 kHz, -20 dB at
        22 kHz. 256 phases with linear interpolation keep timing error
        noise below -80 dB. }
      StepTaps = 32;
      StepPhases = 256;
      StepCutoff = 20000;
      StepBufferSize = 64; { power of two, > StepTaps }
      StepBufferMask = StepBufferSize - 1;

      RingBits = 14;
      RingSize = 1 shl RingBits; { ~370 ms }
      RingMask = RingSize - 1;

      { Ring fill target, in video frames of samples, measured right after
        a frame has been emulated (the fill's peak) }
      InitialTargetFrames = 2.5;
      MaxTargetFrames = 6;

      { Rate controller; tuned in simulation for zero underruns at up to
        1% clock mismatch with frame timing jitter }
      Kp = 0.02;
      Ki = 0.0005;
      FillSmoothing = 0.1;
      MaxIntegral = 0.02;
      MaxRateAdjust = 0.025;

      { Speaker model high-pass, Butterworth. Lowest allowed cutoff: under it
        the filter only blocks DC. }
      MinSpeakerCutoff = 20;
      { A step from rest swings the speaker filter a full level, plus ~9%
        kernel overshoot: leaves headroom below 32767 }
      OutputScale = 26000 / MaxLevel;
      { Underrun fade-out, time constant 256 samples }
      HoldFadeDivisor = 256;
      HoldFadeFactor = HoldFadeDivisor - 1;
      FadeInLength = 256;  { samples }
      { Keep-alive dither: triangular, peak +-KeepAliveNoise LSB, about
        -74 dBFS RMS before the volume control. Far below hearing, but never
        the all-zero signal that puts DACs into mute. }
      KeepAliveNoise = 15;
  private
    { Producer side }
    FClockRate: Int64;
    { FPhase / FClockRate: time since the last output sample, in samples }
    FPhase, FStep: Int64;
    FPhaseScale: Double;
    FLevel: Integer;
    { Row StepPhases is row 0 shifted by a whole sample, for interpolation }
    FKernel: array[0..StepPhases, 0..StepTaps - 1] of Single;
    { Pending step contributions, starting with the next output sample }
    FDeltas: array[0..StepBufferSize - 1] of Single;
    FDeltaPos: Integer;
    FIntegrator: Double;
    FQuietSamples: Integer;
    { Speaker high-pass biquad: coefficients and direct form I state }
    FHpB0, FHpB1, FHpB2, FHpA1, FHpA2: Double;
    FHpX1, FHpX2, FHpY1, FHpY2: Double;
    FFramePeriodMs: Integer;
    FSamplesPerFrame: Double;
    FTarget, FFillAverage, FIntegral, FRatio: Double;
    FLastFrameTime: QWord;
    FLastUnderruns: LongWord;
    FPreviousFrameSteady: Boolean;
    FOverruns: LongWord;

    { Shared between threads: each written by one side only, all aligned
      32-bit, so plain loads and stores are atomic. Barriers order them
      against the ring contents. }
    FRing: array[0..RingSize - 1] of SmallInt;
    FWritePos: LongWord; { producer }
    FReadPos: LongWord;  { consumer }
    FPrimeLevel: LongWord; { producer }
    FMuted: LongBool;    { main thread }
    FUnderruns: LongWord; { consumer }
    FStarved: LongBool;  { consumer }

    { Consumer side }
    FHeld: Integer;
    FNoiseState: LongWord;
    FFadeIn: Integer;

    FStream: TAudioStream;
    FStreamOpen: Boolean;

    { Diagnostics: every sample made, as a WAV file (producer side) }
    FCapture: TStream;

    procedure DesignKernel;
    procedure DesignSpeakerFilter(ACutoff: Integer);
    procedure AddStep(ALevel: Integer);
    procedure EmitSample;
    procedure PushSample(AValue: Double);
    function GetFill: Integer;
    function GetLatencyMs: Double;
    procedure SetMuted(AValue: Boolean);
    function GetMuted: Boolean;
  public
    constructor Create(AClockRate, AFramesPerSecond: Integer;
      ASpeakerCutoff: Integer = DefaultSpeakerCutoff);
    destructor Destroy; override;

    { Start and stop the raylib audio stream; InitAudioDevice must have been
      called. Only one instance can be open at a time. }
    procedure Open;
    procedure Close;

    { Producer: one call per machine clock, ALevel in 0..MaxLevel. The level
      is the speaker's from the start of this tick. }
    procedure Tick(ALevel: Integer); inline;
    { Producer: once per video frame, after the frame's ticks. AComplete is
      False when the frame was cut short (pause, debugger, error), so that
      the starvation it causes is not taken for a device problem. }
    procedure EndFrame(AComplete: Boolean);

    { Consumer: fill AFrames mono 16-bit samples }
    procedure Render(AOut: PSmallInt; AFrames: Integer);

    property Muted: Boolean read GetMuted write SetMuted;

    { Diagnostics: write every sample made to a 16-bit mono WAV file, before
      the ring, until the instance is freed }
    procedure StartCapture(const AFileName: String);

    { Diagnostics }
    property Fill: Integer read GetFill;
    property LatencyMs: Double read GetLatencyMs;
    property Ratio: Double read FRatio;
    property Underruns: LongWord read FUnderruns;
    property Overruns: LongWord read FOverruns;
  end;

implementation

var
  OpenInstance: TSpeakerSound = Nil;

procedure AudioCallback(ABuffer: Pointer; AFrames: LongWord); cdecl;
begin
  { Runs on the device thread, under raylib's audio lock: Close clears the
    callback under the same lock before the instance goes away }
  if Assigned(OpenInstance) then
    OpenInstance.Render(PSmallInt(ABuffer), AFrames)
  else
    FillChar(ABuffer^, AFrames * SizeOf(SmallInt), 0);
end;

{ TSpeakerSound }

constructor TSpeakerSound.Create(AClockRate, AFramesPerSecond: Integer;
  ASpeakerCutoff: Integer);
begin
  inherited Create;
  { One output sample per tick at most: true for any real machine clock }
  FClockRate := Max(AClockRate, 2 * SampleRate);
  FPhaseScale := StepPhases / FClockRate;
  FFramePeriodMs := 1000 div Max(AFramesPerSecond, 1);
  FSamplesPerFrame := SampleRate / Max(AFramesPerSecond, 1);

  FRatio := 1;
  FStep := SampleRate;
  FTarget := InitialTargetFrames * FSamplesPerFrame;
  FFillAverage := FTarget;
  FPrimeLevel := Round(FTarget);
  FStarved := True; { start silent, play once primed }
  FNoiseState := $9E3779B9;

  DesignKernel;
  DesignSpeakerFilter(EnsureRange(ASpeakerCutoff, MinSpeakerCutoff, SampleRate div 4));
end;

procedure TSpeakerSound.DesignSpeakerFilter(ACutoff: Integer);
var
  W0, Alpha, CosW0, A0: Double;
begin
  { RBJ cookbook high-pass, Q = 1/sqrt(2) }
  W0 := 2 * Pi * ACutoff / SampleRate;
  CosW0 := Cos(W0);
  Alpha := Sin(W0) / Sqrt(2);
  A0 := 1 + Alpha;
  FHpB0 := (1 + CosW0) / 2 / A0;
  FHpB1 := -(1 + CosW0) / A0;
  FHpB2 := FHpB0;
  FHpA1 := -2 * CosW0 / A0;
  FHpA2 := (1 - Alpha) / A0;
end;

destructor TSpeakerSound.Destroy;
var
  Size: LongWord;
begin
  Close;

  if Assigned(FCapture) then
  begin
    { Fill in the RIFF and data chunk sizes }
    Size := FCapture.Size - 8;
    FCapture.Position := 4;
    FCapture.WriteBuffer(Size, 4);
    Size := Size - 36;
    FCapture.Position := 40;
    FCapture.WriteBuffer(Size, 4);
    FreeAndNil(FCapture);
  end;

  inherited Destroy;
end;

procedure TSpeakerSound.StartCapture(const AFileName: String);
type
  TWavHeader = packed record
    Riff: array[0..3] of AnsiChar;
    RiffSize: LongWord;
    Wave, Fmt: array[0..3] of AnsiChar;
    FmtSize: LongWord;
    Format, Channels: Word;
    Rate, ByteRate: LongWord;
    BlockAlign, Bits: Word;
    Data: array[0..3] of AnsiChar;
    DataSize: LongWord;
  end;
var
  Header: TWavHeader;
begin
  if Assigned(FCapture) then Exit;
  Header.Riff := 'RIFF';
  Header.RiffSize := 36;
  Header.Wave := 'WAVE';
  Header.Fmt := 'fmt ';
  Header.FmtSize := 16;
  Header.Format := 1;
  Header.Channels := 1;
  Header.Rate := SampleRate;
  Header.ByteRate := SampleRate * SizeOf(SmallInt);
  Header.BlockAlign := SizeOf(SmallInt);
  Header.Bits := 16;
  Header.Data := 'data';
  Header.DataSize := 0;
  FCapture := TBufferedFileStream.Create(AFileName, fmCreate);
  FCapture.WriteBuffer(Header, SizeOf(Header));
end;

procedure TSpeakerSound.DesignKernel;
var
  P, K: Integer;
  T, X, Fc, Half, Sum: Double;
  Row: array[0..StepTaps - 1] of Double;
begin
  { Impulse response of the band limit, centred StepTaps / 2 samples late.
    Row P is for a step P / StepPhases of a sample after the last output
    sample; tap K lands on the K-th output sample after it. Each row sums to
    1, so a step always settles at exactly its height. }
  Fc := StepCutoff / SampleRate;
  Half := StepTaps / 2;
  for P := 0 to StepPhases do
  begin
    Sum := 0;
    for K := 0 to StepTaps - 1 do
    begin
      T := 1 + K - P / StepPhases - Half;
      X := (T + Half) / (2 * Half);
      if IsZero(T) then
        Row[K] := 2 * Fc
      else
        Row[K] := Sin(2 * Pi * Fc * T) / (Pi * T);
      if (X <= 0) or (X >= 1) then
        Row[K] := 0
      else
        Row[K] := Row[K] * (0.42 - 0.5 * Cos(2 * Pi * X) + 0.08 * Cos(4 * Pi * X));
      Sum := Sum + Row[K];
    end;
    for K := 0 to StepTaps - 1 do
      FKernel[P, K] := Row[K] / Sum;
  end;
end;

procedure TSpeakerSound.Open;
begin
  if FStreamOpen then Exit;
  if Assigned(OpenInstance) then
    raise Exception.Create('Another speaker sound stream is already open');

  OpenInstance := Self;
  { With a callback the stream's own buffer goes unused: raylib calls back
    from the device thread for exactly as many frames as it needs }
  SetAudioStreamBufferSizeDefault(Round(FSamplesPerFrame));
  FStream := LoadAudioStream(SampleRate, 16, 1);
  SetAudioStreamCallback(FStream, @AudioCallback);
  PlayAudioStream(FStream);
  FStreamOpen := True;
end;

procedure TSpeakerSound.Close;
begin
  if not FStreamOpen then Exit;
  SetAudioStreamCallback(FStream, Nil);
  StopAudioStream(FStream);
  UnloadAudioStream(FStream);
  FStreamOpen := False;
  OpenInstance := Nil;
end;

procedure TSpeakerSound.Tick(ALevel: Integer);
begin
  if ALevel <> FLevel then AddStep(ALevel);
  Inc(FPhase, FStep);
  if FPhase >= FClockRate then EmitSample;
end;

procedure TSpeakerSound.AddStep(ALevel: Integer);
var
  X, A, Delta: Single;
  P, K: Integer;
  Row0, Row1: PSingle;
begin
  Delta := ALevel - FLevel;
  FLevel := ALevel;
  FQuietSamples := 0;

  X := FPhase * FPhaseScale;
  P := Trunc(X);
  A := X - P;
  Row0 := @FKernel[P, 0];
  Row1 := @FKernel[P + 1, 0];

  for K := 0 to StepTaps - 1 do
    FDeltas[(FDeltaPos + K) and StepBufferMask] :=
      FDeltas[(FDeltaPos + K) and StepBufferMask] +
      Delta * (Row0[K] + A * (Row1[K] - Row0[K]));
end;

procedure TSpeakerSound.EmitSample;
begin
  Dec(FPhase, FClockRate);
  FIntegrator := FIntegrator + FDeltas[FDeltaPos];
  FDeltas[FDeltaPos] := 0;
  FDeltaPos := (FDeltaPos + 1) and StepBufferMask;

  { Once every step has fully settled, the integrator must equal the level:
    re-anchor it, so that rounding never accumulates }
  Inc(FQuietSamples);
  if FQuietSamples = StepTaps then
  begin
    FIntegrator := FLevel;
    FillChar(FDeltas, SizeOf(FDeltas), 0);
  end;

  PushSample(FIntegrator);
end;

procedure TSpeakerSound.PushSample(AValue: Double);
var
  Y: Double;
  Sample: SmallInt;
begin
  Y := FHpB0 * AValue + FHpB1 * FHpX1 + FHpB2 * FHpX2
    - FHpA1 * FHpY1 - FHpA2 * FHpY2;
  if Abs(Y) < 1E-6 then Y := 0; { no denormals while silent }
  FHpX2 := FHpX1;
  FHpX1 := AValue;
  FHpY2 := FHpY1;
  FHpY1 := Y;
  Sample := EnsureRange(Round(Y * OutputScale), -32767, 32767);

  if Assigned(FCapture) then FCapture.WriteBuffer(Sample, SizeOf(Sample));

  if (FWritePos - FReadPos) >= RingSize then
  begin
    Inc(FOverruns);
    Exit;
  end;

  FRing[FWritePos and RingMask] := Sample;
  WriteBarrier;
  FWritePos := FWritePos + 1;
end;

procedure TSpeakerSound.EndFrame(AComplete: Boolean);
var
  Now: QWord;
  Steady: Boolean;
  UnderrunCount: LongWord;
  Error: Double;
begin
  Now := GetTickCount64;
  { Steady: the emulator made this frame's samples on time }
  Steady := AComplete and (Now - FLastFrameTime <= 5 * FFramePeriodMs div 2);
  FLastFrameTime := Now;

  UnderrunCount := FUnderruns;
  if UnderrunCount <> FLastUnderruns then
  begin
    FLastUnderruns := UnderrunCount;
    if Steady and FPreviousFrameSteady then
    begin
      FTarget := Min(FTarget + FSamplesPerFrame / 2,
        MaxTargetFrames * FSamplesPerFrame);
      FPrimeLevel := Round(FTarget);
    end;
  end;
  FPreviousFrameSteady := Steady;

  if FStarved or not Steady then
  begin
    { No consumption to measure, or no production: hold the rate }
    FFillAverage := FTarget;
    Exit;
  end;

  FFillAverage := FFillAverage + FillSmoothing * (Fill - FFillAverage);
  Error := (FTarget - FFillAverage) / FTarget;
  FIntegral := EnsureRange(FIntegral + Ki * Error, -MaxIntegral, MaxIntegral);
  FRatio := 1 + EnsureRange(Kp * Error + FIntegral, -MaxRateAdjust, MaxRateAdjust);
  FStep := Round(SampleRate * FRatio);
end;

procedure TSpeakerSound.Render(AOut: PSmallInt; AFrames: Integer);
var
  ReadPos, Available: LongWord;
  I, Sample: Integer;
begin
  Available := FWritePos;
  ReadBarrier;
  ReadPos := FReadPos;
  Available := Available - ReadPos;

  if FStarved and (Available >= FPrimeLevel) then
  begin
    FStarved := False;
    FFadeIn := 0;
  end;

  for I := 0 to AFrames - 1 do
  begin
    if not FStarved then
    begin
      if Available > 0 then
      begin
        Sample := FRing[ReadPos and RingMask];
        Inc(ReadPos);
        Dec(Available);
        if FFadeIn < FadeInLength then
        begin
          Sample := Sample * FFadeIn div FadeInLength;
          Inc(FFadeIn);
        end;
        FHeld := Sample;
      end else
      begin
        FStarved := True;
        Inc(FUnderruns);
      end;
    end;

    if FStarved then
    begin
      { Exponential decay; truncation turns the tail linear, down to 0 }
      FHeld := FHeld * HoldFadeFactor div HoldFadeDivisor;
      Sample := FHeld;
    end;

    if FMuted then Sample := 0;

    { xorshift32; two 4-bit fields make the triangular distribution }
    FNoiseState := FNoiseState xor (FNoiseState shl 13);
    FNoiseState := FNoiseState xor (FNoiseState shr 17);
    FNoiseState := FNoiseState xor (FNoiseState shl 5);
    Sample := Sample + Integer(FNoiseState and $F) + Integer((FNoiseState shr 8) and $F)
      - KeepAliveNoise;

    AOut[I] := EnsureRange(Sample, -32768, 32767);
  end;

  ReadWriteBarrier;
  FReadPos := ReadPos;
end;

function TSpeakerSound.GetFill: Integer;
var
  ReadPos: LongWord;
begin
  ReadPos := FReadPos;
  ReadBarrier;
  Result := Integer(FWritePos - ReadPos);
end;

function TSpeakerSound.GetLatencyMs: Double;
begin
  Result := Fill * 1000 / SampleRate;
end;

procedure TSpeakerSound.SetMuted(AValue: Boolean);
begin
  FMuted := AValue;
end;

function TSpeakerSound.GetMuted: Boolean;
begin
  Result := FMuted;
end;

end.

unit PasLibVlcCrossfadePlayer;
{
  ============================================================================
  PasLibVlcCrossfadePlayer.pas
  Author: Lara Miriam Tamy del Fabro (LaMitaOne)
  ---------------------------------------------------------------------------
  Dual-Deck Crossfade Player based on PasLibVlc (libvlc 3.x) with custom
  DirectSound audio mixer and live PCM visualizer tap.

  Architecture & Goals:
    - Drop-in wrapper component around TWO TPasLibVlcPlayer instances
      (Deck A & Deck B), replacing legacy DSPack setups for audio, video,
      and web streams.
    - Both decks register with their own user_data (= pointer to the
      per-deck state structure with DeckIndex 0/1) via
      libvlc_audio_set_callbacks(). There is NO global singleton limit:
      each component instance manages its own two decks independently.
    - LibVLC pushes S16N / 44.1 kHz / stereo PCM into a dedicated lock-free
      SPSC ring buffer per deck (Single-Producer = VLC audio thread,
      Single-Consumer = custom DirectSound mixer thread).
    - FadeOutAndPause: 1500 ms volume ramp (1.0 -> 0.0) inside the audio
      mixer while LibVLC continues delivering samples. Only once the ramp
      reaches 0 does the audio consumer (mixer) post a WM_USER message via
      PostMessage() to the component's hidden VCL window, which then calls
      <Deck>.Player.Pause safely on the main thread.
      Resume ramps the volume back up from 0.0 -> 1.0 (FadeIn).
    - CrossfadeTo(NextMrl): starts the next track on the inactive deck
      (with optional video window crossfade/swap) and mixes both PCM ring
      buffers across CrossfadeTimeMs:
      SampleA * (1 - t) + SampleB * t (linear or equal-power curve).
    - OnAudioSamples: forwards the final mixed stereo PCM samples directly
      to waveform / spectrum visualizers.
    - 100% Delphi 7 compatible: no generics, no anonymous methods, no class
      helpers, no inline vars, no Exit(Value) - classic Object Pascal
      (Windows, Messages, Classes, DirectSound bindings, PasLibVlcUnit,
      PasLibVlcClassUnit, PasLibVlcPlayerUnit).

  Threading Model:
    - VLC audio thread(s) : Pushes samples into Deck 0/1 ring buffer (Producer)
    - Mixer thread        : Pulls from both ring buffers, applies fade ramps,
                            writes to DirectSound streaming buffer, fires
                            OnAudioSamples tap, posts WM_USER messages upon
                            ramp / crossfade completion
    - VCL main thread     : Handles all player commands (Play/Pause/Stop)
                            and receives WM_USER messages from the mixer
    - The ring buffer is lock-free (SPSC, power-of-two capacity, using
      InterlockedExchange as publish barrier; assumes x86/x64 TSO).
    - Flush (VLC stop/seek) is resolved cooperatively: the producer sets a
      flush flag and the mixer drains the ring buffer (the read cursor is
      exclusively updated by the consumer, preserving SPSC invariants).

  Known Design Boundaries:
    - Audio output format is fixed to S16N / 44.1 kHz / stereo; LibVLC
      resamples internally. Video continues through the standard libvlc vout.
    - OnAudioSamples is invoked on the mixer thread: handlers must be fast
      and copy sample data if further asynchronous processing is needed.
    - Windows only (DirectSound). Without dsound.dll, the component falls
      back to a timer loop (continues mixing and firing OnAudioSamples
      silently).

  Minimal Usage:
    XFade := TPasLibVlcCrossfadePlayer.Create(Self);
    XFade.VideoParent := Panel1;          // Video surface container
    XFade.OnAudioSamples := MyVisTap;     // Optional: waveform / spectrum
    XFade.CrossfadeTimeMs := 4000;
    XFade.Play('http://stream.example.com/live');        // Deck A
    ...
    XFade.CrossfadeTo('c:\music\next.mp3');              // A -> B
    XFade.FadeOutAndPause;                               // 1500 ms ramp
    XFade.ResumeWithFadeIn;                              // 0.0 -> 1.0

  Compatibility: Delphi 7 - Delphi 11/12/13 (Win32 + Win64).
  Requires: PasLibVlcUnit.pas, PasLibVlcClassUnit.pas, PasLibVlcPlayerUnit.pas
  from PasLibVlc (c) Robert Jedrzejczyk + libvlc 3.x (VideoLAN, LGPL).
  ---------------------------------------------------------------------------
  Copyright (c) 2026 Lara Miriam Tamy del Fabro (LaMitaOne)
  Licensed under the MIT License; libvlc itself remains LGPL (videolan.org).
  ============================================================================
}


interface

uses
  Windows, Messages, Classes, Graphics, SysUtils, Controls, Math, ExtCtrls,
  PasLibVlcUnit, PasLibVlcClassUnit, PasLibVlcPlayerUnit;

const
  { Audio format of the internal mixer (spec: S16N 44.1 kHz stereo) }
  XFADE_SAMPLE_RATE  = 44100;
  XFADE_CHANNELS     = 2;
  XFADE_BYTES_SAMPLE = 2;                          // SmallInt
  XFADE_FRAME_BYTES  = XFADE_CHANNELS * XFADE_BYTES_SAMPLE;

  { Ring buffer: 2^16 frames = 65536 frames, ~1.49 s @ 44.1 kHz per deck }
  XFADE_RING_POWER   = 16;
  XFADE_RING_FRAMES  = 1 shl XFADE_RING_POWER;

  { DirectSound streaming buffer }
  XFADE_NOTIFY_COUNT       = 4;                   // notification positions
  XFADE_DEFAULT_BUFFER_MS  = 400;                 // total buffer size in ms
  XFADE_MIN_BUFFER_MS      = 100;
  XFADE_MAX_BUFFER_MS      = 2000;

  { Fade times (spec: 1500 ms fade-out before pause) }
  XFADE_DEFAULT_FADEOUT_MS   = 1500;
  XFADE_DEFAULT_FADEIN_MS    = 1500;
  XFADE_DEFAULT_XFADE_MS     = 4000;

  { Custom messages posted to the component's hidden window.
    Base WM_USER + $300 - collision-free with PasLibVlcPlayerUnit
    (WM_START + $100..$119 there) and clear of the WM_APP range. }
  WM_XFADE_FADEOUT_DONE  = WM_USER + $301;  // wParam = DeckIndex
  WM_XFADE_FADEIN_DONE   = WM_USER + $302;
  WM_XFADE_XFADE_DONE    = WM_USER + $303;  // wParam = new active deck
  WM_XFADE_ALPHA_STEP    = WM_USER + $304;  // wParam = alpha 0..255 (new deck)

  { ---- DirectSound constants (from dsound.h, values verified) ---------- }
  DS_OK                          = 0;
  DSSCL_PRIORITY                 = $00000002;
  DSBCAPS_CTRLVOLUME             = $00000080;
  DSBCAPS_CTRLPOSITIONNOTIFY     = $00000100;
  DSBCAPS_STICKYFOCUS            = $00004000;
  DSBCAPS_GLOBALFOCUS            = $00008000;
  DSBCAPS_GETCURRENTPOSITION2    = $00010000;
  DSBPLAY_LOOPING                = $00000001;
  DSBLOCK_ENTIREBUFFER           = $00000002;
  WAVE_FORMAT_PCM                = $0001;
  DSBPN_OFFSETSTOP               = $FFFFFFFF;

  { IID_IDirectSoundNotify (from dsound.h) }
  IID_IDirectSoundNotify: TGUID =
    '{B0210783-89CD-11D0-AF08-00A0C925CD16}';

  { LibVLC audio format string }
  XFADE_VLC_AUDIO_FMT: AnsiString = 'S16N';

type
  { ---- DirectSound COM bindings (vtable order as in dsound.h) ----------- }
  PWaveFormatExRec = ^TWaveFormatExRec;
  TWaveFormatExRec = record
    wFormatTag      : Word;
    nChannels       : Word;
    nSamplesPerSec  : DWORD;
    nAvgBytesPerSec : DWORD;
    nBlockAlign     : Word;
    wBitsPerSample  : Word;
    cbSize          : Word;
  end;

  PDSBufferDescRec = ^TDSBufferDescRec;
  TDSBufferDescRec = record
    dwSize          : DWORD;
    dwFlags         : DWORD;
    dwBufferBytes   : DWORD;
    dwReserved      : DWORD;
    lpwfxFormat     : PWaveFormatExRec;
    guid3DAlgorithm: TGUID;
  end;

  PDSBPositionNotifyRec = ^TDSBPositionNotifyRec;
  TDSBPositionNotifyRec = record
    dwOffset     : DWORD;
    hEventNotify : THandle;
  end;

  IDirectSoundBuffer = interface;

  IDirectSound = interface(IUnknown)
    ['{279AFA83-4981-11CE-A521-0020AF0BE560}']
    function CreateSoundBuffer(const lpcDSBufferDesc: TDSBufferDescRec;
      out lplpDirectSoundBuffer: IDirectSoundBuffer;
      pUnkOuter: IUnknown): HResult; stdcall;
    function GetCaps(lpDSCaps: Pointer): HResult; stdcall;
    function DuplicateSoundBuffer(lpDsbOriginal: IDirectSoundBuffer;
      out lplpDsbDuplicate: IDirectSoundBuffer): HResult; stdcall;
    function SetCooperativeLevel(hwnd: HWND; dwLevel: DWORD): HResult; stdcall;
    function Compact: HResult; stdcall;
    function GetSpeakerConfig(var lpdwSpeakerConfig: DWORD): HResult; stdcall;
    function SetSpeakerConfig(dwSpeakerConfig: DWORD): HResult; stdcall;
    function Initialize(lpcGuid: Pointer): HResult; stdcall;
  end;

  IDirectSoundBuffer = interface(IUnknown)
    ['{279AFA85-4981-11CE-A521-0020AF0BE560}']
    function GetCaps(lpDSCaps: Pointer): HResult; stdcall;
    function GetCurrentPosition(var lpdwCurrentPlayCursor,
      lpdwCurrentWriteCursor: DWORD): HResult; stdcall;
    function GetFormat(lpwfxFormat: PWaveFormatExRec; dwSizeAllocated: DWORD;
      var lpdwSizeWritten: DWORD): HResult; stdcall;
    function GetVolume(var lplVolume: LongInt): HResult; stdcall;
    function GetPan(var lplPan: LongInt): HResult; stdcall;
    function GetFrequency(var lpdwFrequency: DWORD): HResult; stdcall;
    function GetStatus(var lpdwStatus: DWORD): HResult; stdcall;
    function Initialize(lpDirectSound: IDirectSound;
      const lpcDSBufferDesc: TDSBufferDescRec): HResult; stdcall;
    function Lock(dwOffset, dwBytes: DWORD;
      out ppvAudioPtr1: Pointer; out pdwAudioBytes1: DWORD;
      out ppvAudioPtr2: Pointer; out pdwAudioBytes2: DWORD;
      dwFlags: DWORD): HResult; stdcall;
    function Play(dwReserved1, dwPriority, dwFlags: DWORD): HResult; stdcall;
    function SetCurrentPosition(dwNewPosition: DWORD): HResult; stdcall;
    function SetFormat(const lpcfxFormat: PWaveFormatExRec): HResult; stdcall;
    function SetVolume(lVolume: LongInt): HResult; stdcall;
    function SetPan(lPan: LongInt): HResult; stdcall;
    function SetFrequency(dwFrequency: DWORD): HResult; stdcall;
    function Stop: HResult; stdcall;
    function Unlock(lpvAudioPtr1: Pointer; dwAudioBytes1: DWORD;
      lpvAudioPtr2: Pointer; dwAudioBytes2: DWORD): HResult; stdcall;
    function Restore: HResult; stdcall;
  end;

  IDirectSoundNotify = interface(IUnknown)
    ['{B0210783-89CD-11D0-AF08-00A0C925CD16}']
    function SetNotificationPositions(cPositions: DWORD;
      const lpcPositions: TDSBPositionNotifyRec): HResult; stdcall;
  end;

  { DirectSoundCreate (dsound.dll, loaded dynamically) }
  TDirectSoundCreateFunc = function(lpGUID: Pointer;
    out ppDS: IDirectSound; pUnkOuter: IUnknown): HResult; stdcall;

  { ---- Fade states ------------------------------------------------------- }
  TXFadePhase = (
    xfpIdle,          // no ramp active
    xfpFadeOutPause,  // 1.0 -> 0.0 before pause
    xfpFadeIn,        // 0.0 -> 1.0 after resume
    xfpCrossfade,     // deck A -> B blend
    xfpPausedHold);   // after fade-out: stay muted until resume/play

  TXFadeState = (
    xfsStopped,
    xfsPlaying,
    xfsPausing,        // fade-out running
    xfsPaused,         // fade-out finished, VLC paused
    xfsCrossfading);

  TVideoSwapMode = (
    vsmNone,          // video window left untouched
    vsmSwapAtEnd,     // bring the new deck to front when the crossfade ends
    vsmAlphaBlend);   // WS_EX_LAYERED alpha ramp during the crossfade

  TCrossfadeCurve = (
    cfcLinear,        // SampleA * (1 - t) + SampleB * t   (per spec)
    cfcEqualPower);   // sqrt curve, equal loudness sum

  { ---- Audio channel modes (feature 2) ----------------------------------- }
  { acmStereo/ReverseStereo/Left/Right/Dolby act live on BOTH decks via
    libvlc_audio_set_channel; acmMono is performed by the DirectSound
    mixer as a (L+R) div 2 downmix, because VLC has nothing to switch
    there itself. }
  TVlcAudioChannelMode = (
    acmStereo,          // libvlc_AudioChannel_Stereo
    acmMono,            // mixer downmix (L+R) div 2
    acmReverseStereo,   // libvlc_AudioChannel_RStereo (L/R swapped)
    acmLeft,            // libvlc_AudioChannel_Left
    acmRight,           // libvlc_AudioChannel_Right
    acmDolby);          // libvlc_AudioChannel_Dolbys

  { Fully mixed stereo samples (S16N 44.1 kHz, interleaved LRLRLR) for
    visWaveform / visSpectrum. Called ON THE MIXER THREAD. }
  TAudioSamplesEvent = procedure(Sender: TObject;
    Samples: PSmallInt; SampleFrames: Integer) of object;

  { ---- Pro: shared-memory frame bridge (part A) --------------------------
    Passes the current video frame (RGBA32) on into a shared-memory block
    that external processes (encoders, overlay renderers, analysis tools)
    can open under the name FrameBridgeName. The event additionally
    delivers the same data directly in-process. }
  TVideoFrameEvent = procedure(Sender: TObject; FrameBuffer: PByte;
    Width, Height, Pitch: Integer) of object;

  { ---- Frame-bridge shared-memory header ---------------------------------- }
  { Fixed layout (28 bytes, packed), followed by Width*Height*4 bytes of
    RGBA32. Magic 'VLCF' as marker; FrameCounter is incremented atomically
    (InterlockedIncrement) so readers can reliably detect a frame change.
    Stride = bytes per line (pitch). }
  PFrameBridgeHeader = ^TFrameBridgeHeader;
  TFrameBridgeHeader = packed record
    Magic        : Cardinal;   { $564C4346 = 'VLCF' }
    FrameCounter : Cardinal;   { incremented atomically per frame }
    Width        : Integer;    { pixels }
    Height       : Integer;    { pixels }
    Stride       : Integer;    { bytes per line (pitch) }
    AudioPeakL   : Single;     { 0..1, last measured left level }
    AudioPeakR   : Single;     { 0..1, last measured right level }
  end;

  TXFadeDeckEvent = procedure(Sender: TObject; DeckIndex: Integer) of object;

  TDeckErrorEvent = procedure(Sender: TObject; DeckIndex: Integer;
    Mrl: WideString) of object;

  { ---- Uniform array pointer for S16 samples ----------------------------- }
  { Delphi 7 has no $POINTERMATH ON: PSmallInt cannot be indexed there
    (PSmallInt[i] is not allowed). Hence a dedicated type pointing at a
    static array - which is naturally indexable in D7.
    MaxInt div 4 elements is far more than enough (ring needs 2*65536). }
  TSmallIntArray = array[0..(MaxInt div 4) - 1] of SmallInt;
  PSmallIntArray = ^TSmallIntArray;

  { ---- Lock-free SPSC ring buffer (frames = stereo frames) --------------- }
  PRingBuffer = ^TRingBuffer;
  TRingBuffer = record
    Buf           : PSmallIntArray;  // CapFrames * 2 values (L,R interleaved)
    CapFrames     : Integer;     // power of two
    Mask          : Integer;     // CapFrames - 1
    WriteIdx      : Integer;     // frames produced (monotonic, mod 2^32)
    ReadIdx       : Integer;     // frames consumed (consumer only!)
    DroppedFrames : Integer;     // frames dropped on overflow (statistics)
    OverflowCount  : Integer;    // number of overflows (statistics)
    FlushPending  : Boolean;    // producer -> consumer: drain the ring
  end;

  { Forward declaration }
  TPasLibVlcCrossfadePlayer = class;

  PXFadeDeck = ^TXFadeDeck;
  { Per-deck data structure. The ADDRESS of this record is passed as
    user_data to libvlc_audio_set_callbacks() - every component instance
    therefore has its OWN two deck identifiers, no global singleton.
    DeckIndex 0 = deck A, 1 = deck B. }
  TXFadeDeck = record
    Owner         : TPasLibVlcCrossfadePlayer;
    DeckIndex     : Integer;               // 0 or 1
    Player        : TPasLibVlcPlayer;     // VLC deck (TCustomPanel)
    Ring          : TRingBuffer;
    AudioInstalled: Boolean;             // callbacks registered on p_mi
    PausedByVLC   : Boolean;
    LastMrl       : WideString;
    { TODO 2b fix: filter key ('blur:sepia:transform' or '') that was in
      the deck player's StartOptions when it was CREATED (libvlc_new).
      If the key changes, the player must be recreated - StartOptions
      only take effect when the VLC instance is created. }
    ActiveFilterKey: string;
  end;

  { Mixer thread: consumes both ring buffers, applies the fade ramps,
    writes to the DirectSound streaming buffer and fires OnAudioSamples. }
  TXFadeMixerThread = class(TThread)
  private
    FOwner: TPasLibVlcCrossfadePlayer;
  protected
    procedure Execute; override;
  public
    constructor Create(AOwner: TPasLibVlcCrossfadePlayer);
  end;


  { ========================================================================
    TPasLibVlcCrossfadePlayer
    ------------------------------------------------------------------------
    Drop-in component around two TPasLibVlcPlayer instances (deck A & deck
    B) with its own DirectSound mixer, FadeOutAndPause, CrossfadeTo and
    OnAudioSamples tap. Design-compatible with Delphi 7 and Delphi
    11/12/13, Win32 and Win64.
    ======================================================================== }
  TPasLibVlcCrossfadePlayer = class(TComponent)
  private
    { --- Decks ----------------------------------------------------------- }
    FDecks         : array[0..1] of TXFadeDeck;
    FActiveDeck    : Integer;                      // 0 = A, 1 = B
    FDeckSwapMode  : TVideoSwapMode;

    { --- Mixing/fade parameters ------------------------------------------- }
    FCrossfadeTimeMs : DWORD;
    FFadeOutTimeMs   : DWORD;
    FFadeInTimeMs    : DWORD;
    FCurve           : TCrossfadeCurve;
    FMasterVolume    : Double;                    // 0.0 .. 1.0
    FMute            : Boolean;

    { --- Fade state machine (only the mixer thread writes) ----------------- }
    FPhase          : TXFadePhase;                 // current ramp
    FFadePos        : DWORD;                      // ramp frames so far
    FFadeLen        : DWORD;                      // ramp length in frames
    FPendingDeck    : Integer;                   // target deck of the crossfade
    FXFadeStartPending: Boolean;                 // deck B waiting to start
    FXFadeNextMrl   : WideString;
    FPausedSilent   : Boolean;     // pause hold: write silence into the DS buffer

    { --- Switches (published properties) ---------------------------------- }
    FAudioCrossfadeEnabled : Boolean;   // False: CrossfadeTo switches hard
    FVideoCrossfadeEnabled : Boolean;   // False: no video alpha/swap
    FVisualizerEnabled     : Boolean;   // False: do not fire OnAudioSamples

    { --- Pro: zoom & panning (feature 1) ----------------------------------- }
    { TRUE zoom-to-point via window scaling: both deck players sit inside
      an inner container panel FZoomPanel which is moved/enlarged via
      SetBounds. The outer FVideoParent automatically clips the overhang
      (Windows HWND clipping). No more crop_geometry - the renderer scales
      the video into the window, we scale the window. Works with every
      renderer, zooms exactly at the mouse pointer and allows smooth
      drag panning. }
    FZoomScale      : Single;            // 1.0 = not zoomed
    FZoomRect       : TRect;             // current crop in video pixels
    FZoomPanel      : TPanel;            // inner deck container (clipper)
    FZoomOriginX    : Integer;           // window offset X (pixels in parent)
    FZoomOriginY    : Integer;           // window offset Y (pixels in parent)

    { --- Pro: audio channels & equalizer (feature 2) ------------------------ }
    FAudioChannelMode      : TVlcAudioChannelMode;
    FEqualizerEnabled      : Boolean;
    FEqualizerPreamp       : Single;      // -20.0 .. +20.0 dB
    FEqHandle             : libvlc_equalizer_t_ptr;

    { --- Pro: video filters & rotation (feature 3) -------------------------- }
    FVideoRotation  : Integer;           // 0, 90, 180, 270
    FMirrorHoriz    : Boolean;
    FMirrorVert     : Boolean;
    FDeinterlaceMode: string;            // '', blend, bob, yadif...
    FFilterBlur     : Boolean;
    FFilterSharpen  : Boolean;
    FFilterSepia    : Boolean;
    FFilterEdge     : Boolean;
    FFilterGradient : Boolean;
    FFilterNoise    : Boolean;
    FFilterPsychedelic: Boolean;
    FFilterPosterize: Boolean;
    FFilterPuzzle   : Boolean;
    FFilterWave     : Boolean;
    FFilterBlackAndWhite: Boolean;       // live: adjust Saturation = 0

    { --- Pro: live picture controls (TODO 2a) ------------------------------- }
    { Take effect immediately without reload via libvlc_video_set_adjust_
      int/float (VLC 3.x adjust filter). Ranges as in the libVLC docs:
      contrast 0.0..2.0 (1.0), brightness 0.0..2.0 (1.0), hue 0..360 (0),
      saturation 0.0..3.0 (1.0), gamma 0.01..10.0 (1.0). }
    FAdjustEnabled   : Boolean;          // adjust filter generally on
    FContrast        : Single;            // 1.0 = neutral
    FBrightness      : Single;            // 1.0 = neutral
    FHue             : Integer;           // 0..360, 0 = neutral
    FSaturation      : Single;            // 1.0 = neutral
    FGamma           : Single;            // 1.0 = neutral

    { --- Pro: caching / restream / Chromecast (feature 6) -------------------- }
    FFileCachingMs        : Integer;      // Default 300
    FNetworkCachingMs     : Integer;      // Default 1000
    FRestreamEnabled      : Boolean;      // Default False
    FRestreamUrl          : string;
    FRestreamLocalDisplay : Boolean;      // Default True
    FChromecastEnabled    : Boolean;      // Default False
    FChromecastIP         : string;

    { --- Pro: delays (feature 5) --------------------------------------------- }
    FAudioDelayMs         : Integer;
    FSubtitleDelayMs      : Integer;

    { --- Direct audio path ------------------------------------------------- }
    FDirectSound    : IDirectSound;               // COM, stdcall-vtable
    FDSBuffer       : IDirectSoundBuffer;
    FDSNotify       : IDirectSoundNotify;
    FNotifyEvents   : array[0..XFADE_NOTIFY_COUNT - 1] of THandle;
    FStopEvent      : THandle;                     // thread end
    FDSBufferSize   : DWORD;                       // size of the DS buffer in bytes
    FDSWritePos     : DWORD;                       // next write position
    FLastPlayCursor : DWORD;
    FStreamMs       : DWORD;                       // output buffer time

    { --- Threading / window ------------------------------------------------ }
    FMixer          : TXFadeMixerThread;
    FHiddenWnd      : HWND;                         // hidden VCL window
    FWindowCreated  : Boolean;
    FShuttingDown   : Boolean;
    FLibVlcLoaded   : Boolean;                     // DLL loaded successfully

    { --- Video parent (both decks dock here) ------------------------------- }
    FVideoParent    : TWinControl;

    { --- Visuals tap ------------------------------------------------------- }
    FOnAudioSamples : TAudioSamplesEvent;
    FOnFadeOutDone  : TXFadeDeckEvent;
    FOnFadeInDone   : TXFadeDeckEvent;
    FOnCrossfadeDone: TXFadeDeckEvent;
    FOnDeckError    : TDeckErrorEvent;
    FOnMixFrame     : TNotifyEvent;                // optional, per frame

    { --- Pro: shared-memory frame bridge (part A) -------------------------- }
    FFrameBridgeEnabled : Boolean;                 // Default False
    FFrameBridgeName    : string;                   // Default 'Local\PasLibVlcFrameBridge'
    FOnVideoFrame       : TVideoFrameEvent;
    FShmMapHandle       : THandle;                  // CreateFileMapping handle
    FShmBase           : Pointer;                   // MapViewOfFile base
    FShmViewSize       : DWORD;                     // mapped size
    FShmMaxFrames      : Integer;                   // header + RGBA32 frame
    { Video callback bridge state (per deck): VLC renders RGBA32 directly
      into our lock plane, the display callback writes the header }
    FBridgeDeck        : Integer;                   { deck with active video }

    { --- Internal helpers --------------------------------------------------- }
    function  GetDeck(AIndex: Integer): TPasLibVlcPlayer;
    function  GetActivePlayer: TPasLibVlcPlayer;
    function  GetPendingPlayer: TPasLibVlcPlayer;
    function  GetState: TXFadeState;
    procedure SetMasterVolume(const Value: Double);
    procedure SetMute(const Value: Boolean);
    procedure SetStreamBufferMs(const Value: DWORD);
    procedure SetCurve(const Value: TCrossfadeCurve);
    procedure SetCrossfadeTimeMs(const Value: DWORD);
    procedure SetFadeOutTimeMs(const Value: DWORD);
    procedure SetFadeInTimeMs(const Value: DWORD);
    procedure SetVideoSwapMode(const Value: TVideoSwapMode);
    procedure SetAudioCrossfadeEnabled(const Value: Boolean);
    procedure SetVideoCrossfadeEnabled(const Value: Boolean);
    procedure SetVisualizerEnabled(const Value: Boolean);

    { --- Window procedure (WM_USER dispatcher) ------------------------------ }
    procedure WndProc(var Msg: TMessage);
    procedure HandleFadeOutDone(ADeck: Integer);
    procedure HandleFadeInDone(ADeck: Integer);
    procedure HandleCrossfadeDone;
    procedure HandleAlphaStep(AAlpha: Integer);

    { --- VLC callbacks (cdecl) - registered per deck ------------------------ }
    procedure AttachDeckAudio(ADeck: Integer);
    procedure DetachDeckAudio(ADeck: Integer);

    { --- DirectSound ------------------------------------------------------ }
    function  InitDirectSound: Boolean;
    procedure ShutdownDirectSound;
    function  RefillStreamBuffer: DWORD;           // mixes & writes
    function  WriteFramesToBuffer(AData: Pointer;        // DS-Buffer-Write
      AFrames: Integer): Integer;
    procedure MixerRun;                            // thread main loop
    procedure EnsureRuntime;                       // start mixer + DS lazily
    function  MsgCheckInvalid(ADeck: Integer): Boolean;

    { --- feature helpers (implemented further below) -------------------- }
    procedure SetAudioChannelMode(const Value: TVlcAudioChannelMode);
    procedure SetEqualizerEnabled(const Value: Boolean);
    procedure SetEqualizerPreamp(const Value: Single);
    procedure SetVideoRotation(const Value: Integer);
    procedure SetFilterBlackAndWhite(const Value: Boolean);
    procedure SetDeinterlaceModeProp(const Value: string);
    procedure SetAudioDelayMsProperty(const Value: Integer);
    procedure SetSubtitleDelayMsProperty(const Value: Integer);
    { Picture control setters (TODO 2a): live via adjust on both decks }
    procedure SetVideoAdjustEnabled(const Value: Boolean);
    procedure SetVideoContrast(const Value: Single);
    procedure SetVideoBrightness(const Value: Single);
    procedure SetVideoHue(const Value: Integer);
    procedure SetVideoSaturation(const Value: Single);
    procedure SetVideoGamma(const Value: Single);
    { Options set when loading a medium via libvlc_media_add_option:
      filters, rotation, deinterlace, caching, restream, Chromecast.
      Fills AOptions as a WideString list. }
    procedure BuildMediaOptions(AOptions: TStrings);
    { apply AudioChannelMode + EQ + zoom live to a deck (after start) }
    procedure ApplyAudioChannelToDeck(ADeck: Integer);
    procedure ApplyEqualizerToDeck(ADeck: Integer);
    procedure ApplyBlackAndWhiteLive;
    function  AppendFilterName(const AList, AName: string): string;
    { get the deck's active video size (VideoParent bounds) }
    function  GetDeckVideoSize(ADeck: Integer; var VW, VH: Integer): Boolean;
    { Track/title descriptions of a deck into AList ("Name|Id") }
    procedure FetchTrackList(ADeck: Integer; AList: TStrings;
      AKind: Integer);   // 0=Audio 1=Subtitle 2=Title

    { --- True zoom-to-point (TODO 1): container engine ----------------------- }
    { Create the inner container panel / re-dock it as needed. Contains
      BOTH deck players (alClient); it is moved and enlarged via SetBounds -
      the outer FVideoParent clips the overhang. }
    procedure EnsureZoomPanel;
    { Apply the FZoomPanel layout from FZoomScale/origin onto FVideoParent:
      SetBounds(OriginX, OriginY, Round(W*Scale), Round(H*Scale)). For
      scale <= 1.0: full-cover in the parent (alClient-like by hand, so we
      control the offsets). }
    procedure ApplyZoomPanelLayout;
    { Apply the picture controls (brightness/contrast/...) to a deck }
    procedure ApplyVideoAdjustToDeck(ADeck: Integer);
    { VLC 3.x filter reliability (TODO 2b): write the current video filter
      list as '--video-filter=...' into the deck's StartOptions - BEFORE
      the VLC instance is created (libvlc_new). Idempotent: old
      --video-filter entries are removed first. }
    procedure SyncDeckFilterStartOptions(ADeck: Integer);
    { Returns the exact current filter string ('blur:sepia:transform' or
      '' without filters) - identical to what SyncDeckFilterStartOptions
      writes as --video-filter=... into the StartOptions. Serves as the
      key for detecting whether the filter selection has changed. }
    function  BuildFilterKey: string;
    { VLC 3.x fix: because StartOptions are only honored at libvlc_new,
      the deck player must be DESTROYED and recreated when the filter
      list has changed. Checks the key, removes the old player if needed
      (Detach -> Stop -> Free), creates a fresh one (GetDeck docks it in
      FZoomPanel) and writes the new --video-filter StartOptions BEFORE
      any GetPlayerHandle() (libvlc_new) is called. }
    procedure RecreateDeckIfFilterChanged(ADeck: Integer);

    { --- Pro: shared-memory frame bridge (part A) -------------------------- }
    procedure SetFrameBridgeEnabled(const Value: Boolean);
    procedure SetFrameBridgeName(const Value: string);
    { Open/close the SHM (CreateFileMapping + MapViewOfFile) }
    procedure BridgeOpen;
    procedure BridgeClose;
    { Write frame data + header into the SHM and increment FrameCounter
      atomically; additionally fires OnVideoFrame (on the VLC callback
      thread!) }
    procedure BridgeWriteFrame(AFrameBuffer: PByte; AWidth, AHeight,
      APitch: Integer);
    { Update the audio levels in the header (called from the mixer thread
      - atomic enough, since the singles are aligned) }
    procedure BridgeUpdatePeaks(APeakL, APeakR: Single);
    { Peak (0..1) of one channel (0=L, 1=R) in the current mix chunk -
      AMix points at the mixer thread's interleaved LRLRLR buffer }
    function  BridgeChunkPeak(AMix: PSmallIntArray; ACanal,
      AFrames: Integer): Single;
    { Enable the video callbacks on the deck (set_format RV32 +
      set_callbacks with the global cdecl thunks). Must be called BEFORE
      Play - PlayOnDeck/CrossfadeTo do this automatically. }
    procedure EnsureBridgeOnDeck(ADeck: Integer);
    { Callback bodies (called by the thunk with the object) }
    function  BridgeVideoLock(opaque: Pointer; planes: PVCBPlanes): Pointer;
    procedure BridgeVideoUnlock(opaque: Pointer; picture: Pointer;
      planes: PVCBPlanes);
    procedure BridgeVideoDisplay(opaque: Pointer; picture: Pointer);

  protected
    procedure Loaded; override;
    procedure Notification(AComponent: TComponent;
      Operation: TOperation); override;

    { Callback from the mixer thread: ramp finished -> notify the VCL }
    procedure MixerPostFadeOutDone(ADeck: Integer); virtual;
    procedure MixerPostFadeInDone(ADeck: Integer); virtual;
    procedure MixerPostCrossfadeDone; virtual;
    procedure MixerPostAlphaStep(AAlpha: Integer); virtual;
    procedure MixerRaiseDeckError(ADeck: Integer; const AMrl: WideString); virtual;

    { Callback from the mixer thread when the inactive deck delivers
      samples for the first time during a crossfade (for options) }
    procedure MixerCrossfadeTargetReady(ADeck: Integer); virtual;

  public
    constructor Create(AOwner: TComponent); override;
    destructor  Destroy; override;

    { --- Transport -------------------------------------------------------- }
    procedure Play(const AMrl: WideString);             // active deck
    procedure PlayOnDeck(ADeck: Integer; const AMrl: WideString);
    procedure FadeOutAndPause;                            // 1500 ms ramp
    procedure ResumeWithFadeIn;                           // 0.0 -> 1.0
    procedure Pause;                                      // hard (no ramp)
    procedure Resume;                                     // hard (no ramp)
    procedure Stop;                                       // both decks
    procedure CrossfadeTo(const ANextMrl: WideString);   // Track->Track

    { --- Pro: zoom & panning (feature 1) ------------------------------------ }
    procedure ZoomAtPoint(ANewScale: Single; AMouseX, AMouseY: Integer);
    procedure PanZoom(ADeltaX, ADeltaY: Integer);
    procedure ResetZoom;

    { --- Pro: equalizer (feature 2) ----------------------------------------- }
    procedure SetEqualizerBand(ABandIndex: Integer; ADbValue: Single);
    function  GetEqualizerBand(ABandIndex: Integer): Single;
    procedure ApplyEqualizerPreset(APresetIndex: Integer);
    procedure GetEqualizerPresetNames(AList: TStrings);

    { --- Pro: video filters (feature 3) ------------------------------------- }
    procedure ReloadCurrentWithFilters;

    { --- Pro: overlays (feature 4) ------------------------------------------- }
    procedure SetLogoOverlay(AEnabled: Boolean; const AFileName: string;
      AX, AY, AOpacity: Integer);
    procedure SetMarqueeOverlay(AEnabled: Boolean; const AText: string;
      AX, AY, AFontSize, AOpacity, AColor: Integer);

    { --- Pro: DVD/Blu-ray navigation (feature 5) ----------------------------- }
    procedure NavigateMenu(AAction: Cardinal);
    procedure GetTitles(AList: TStrings);
    procedure SetTitle(AIndex: Integer);
    procedure GetChapters(AList: TStrings);
    procedure SetChapter(AIndex: Integer);
    procedure GetAudioTracks(AList: TStrings);
    procedure SetAudioTrack(ATrackId: Integer);
    procedure GetSubtitleTracks(AList: TStrings);
    procedure SetSubtitleTrack(ATrackId: Integer);
    procedure LoadSubtitleFile(const AFileName: string);

    { --- Queries ------------------------------------------------------------- }
    function  IsPlaying: Boolean;
    function  IsPaused: Boolean;
    function  IsCrossfading: Boolean;
    function  ActiveDeckIndex: Integer;
    function  GetMediaTime(ADeck: Integer): Int64;
    function  GetMediaLength(ADeck: Integer): Int64;
    function  GetDeckMrl(ADeck: Integer): WideString;
    function  OverflowCount(ADeck: Integer): Integer;

    { --- Low level --------------------------------------------------------- }
    procedure SetVideoParent(AParent: TWinControl);     // for both decks
    procedure ShowVideoDeck(ADeck: Integer);             // bring deck to front

    property Decks[AIndex: Integer]: TPasLibVlcPlayer read GetDeck;
    property Handle: HWND read FHiddenWnd;
    property State: TXFadeState read GetState;
    property ActivePlayer: TPasLibVlcPlayer read GetActivePlayer;
    property VideoParent: TWinControl read FVideoParent write SetVideoParent;
    { Zoom state readable (for UI display "Zoom: 2.5x") }
    property ZoomScale: Single read FZoomScale;
    property ZoomRect: TRect read FZoomRect;
    { Inner deck container panel readable (for advanced UI purposes) }
    property ZoomPanel: TPanel read FZoomPanel;

  published
    { --- Properties ----------------------------------------------------------- }
    property CrossfadeTimeMs: DWORD read FCrossfadeTimeMs
      write SetCrossfadeTimeMs default XFADE_DEFAULT_XFADE_MS;
    property FadeOutTimeMs: DWORD read FFadeOutTimeMs
      write SetFadeOutTimeMs default XFADE_DEFAULT_FADEOUT_MS;
    property FadeInTimeMs: DWORD read FFadeInTimeMs
      write SetFadeInTimeMs default XFADE_DEFAULT_FADEIN_MS;
    property CrossfadeCurve: TCrossfadeCurve read FCurve
      write SetCurve default cfcLinear;
    property MasterVolume: Double read FMasterVolume
      write SetMasterVolume;
    property Mute: Boolean read FMute write SetMute default False;
    property StreamBufferMs: DWORD read FStreamMs
      write SetStreamBufferMs default XFADE_DEFAULT_BUFFER_MS;
    property VideoSwapMode: TVideoSwapMode read FDeckSwapMode
      write SetVideoSwapMode default vsmSwapAtEnd;

    { --- Switches ------------------------------------------------------------- }
    property AudioCrossfadeEnabled: Boolean read FAudioCrossfadeEnabled
      write SetAudioCrossfadeEnabled default True;
    property VideoCrossfadeEnabled: Boolean read FVideoCrossfadeEnabled
      write SetVideoCrossfadeEnabled default True;
    property VisualizerEnabled: Boolean read FVisualizerEnabled
      write SetVisualizerEnabled default False;

    { --- Pro: shared-memory frame bridge (part A) --------------------------- }
    property FrameBridgeEnabled: Boolean read FFrameBridgeEnabled
      write SetFrameBridgeEnabled default False;
    property FrameBridgeName: string read FFrameBridgeName
      write SetFrameBridgeName;

    { --- Pro: audio channels & equalizer (feature 2) -------------------------- }
    property AudioChannelMode: TVlcAudioChannelMode read FAudioChannelMode
      write SetAudioChannelMode default acmStereo;
    property EqualizerEnabled: Boolean read FEqualizerEnabled
      write SetEqualizerEnabled default False;
    property EqualizerPreamp: Single read FEqualizerPreamp
      write SetEqualizerPreamp;

    { --- Pro: video filters & rotation (feature 3) ---------------------------- }
    property VideoRotation: Integer read FVideoRotation
      write SetVideoRotation default 0;
    property MirrorHoriz: Boolean read FMirrorHoriz write FMirrorHoriz
      default False;
    property MirrorVert: Boolean read FMirrorVert write FMirrorVert
      default False;
    property DeinterlaceMode: string read FDeinterlaceMode
      write SetDeinterlaceModeProp;

    { --- Live picture controls (TODO 2a): active immediately, no reload ------ }
    property VideoAdjustEnabled: Boolean read FAdjustEnabled
      write SetVideoAdjustEnabled default False;
    property VideoContrast: Single read FContrast
      write SetVideoContrast;         { 0.0..2.0, 1.0 = neutral }
    property VideoBrightness: Single read FBrightness
      write SetVideoBrightness;      { 0.0..2.0, 1.0 = neutral }
    property VideoHue: Integer read FHue
      write SetVideoHue;             { 0..360, 0 = neutral }
    property VideoSaturation: Single read FSaturation
      write SetVideoSaturation;      { 0.0..3.0, 1.0 = neutral }
    property VideoGamma: Single read FGamma
      write SetVideoGamma;           { 0.01..10.0, 1.0 = neutral }
    property FilterBlur: Boolean read FFilterBlur write FFilterBlur
      default False;
    property FilterSharpen: Boolean read FFilterSharpen write FFilterSharpen
      default False;
    property FilterSepia: Boolean read FFilterSepia write FFilterSepia
      default False;
    property FilterEdge: Boolean read FFilterEdge write FFilterEdge
      default False;
    property FilterGradient: Boolean read FFilterGradient
      write FFilterGradient default False;
    property FilterNoise: Boolean read FFilterNoise write FFilterNoise
      default False;
    property FilterPsychedelic: Boolean read FFilterPsychedelic
      write FFilterPsychedelic default False;
    property FilterPosterize: Boolean read FFilterPosterize
      write FFilterPosterize default False;
    property FilterPuzzle: Boolean read FFilterPuzzle write FFilterPuzzle
      default False;
    property FilterWave: Boolean read FFilterWave write FFilterWave
      default False;
    property FilterBlackAndWhite: Boolean read FFilterBlackAndWhite
      write SetFilterBlackAndWhite default False;

    { --- Pro: caching / restream / Chromecast (feature 6) -------------------- }
    property FileCachingMs: Integer read FFileCachingMs
      write FFileCachingMs default 300;
    property NetworkCachingMs: Integer read FNetworkCachingMs
      write FNetworkCachingMs default 1000;
    property RestreamEnabled: Boolean read FRestreamEnabled
      write FRestreamEnabled default False;
    property RestreamUrl: string read FRestreamUrl write FRestreamUrl;
    property RestreamLocalDisplay: Boolean read FRestreamLocalDisplay
      write FRestreamLocalDisplay default True;
    property ChromecastEnabled: Boolean read FChromecastEnabled
      write FChromecastEnabled default False;
    property ChromecastIP: string read FChromecastIP write FChromecastIP;

    { --- Pro: audio/subtitle delay (feature 5) -------------------------------- }
    property AudioDelayMs: Integer read FAudioDelayMs
      write SetAudioDelayMsProperty default 0;
    property SubtitleDelayMs: Integer read FSubtitleDelayMs
      write SetSubtitleDelayMsProperty default 0;

    { --- Events ----------------------------------------------------------------- }
    property OnAudioSamples: TAudioSamplesEvent read FOnAudioSamples
      write FOnAudioSamples;
    property OnVideoFrame: TVideoFrameEvent read FOnVideoFrame
      write FOnVideoFrame;
    property OnFadeOutDone: TXFadeDeckEvent read FOnFadeOutDone
      write FOnFadeOutDone;
    property OnFadeInDone: TXFadeDeckEvent read FOnFadeInDone
      write FOnFadeInDone;
    property OnCrossfadeDone: TXFadeDeckEvent read FOnCrossfadeDone
      write FOnCrossfadeDone;
    property OnDeckError: TDeckErrorEvent read FOnDeckError
      write FOnDeckError;
    property OnMixFrame: TNotifyEvent read FOnMixFrame write FOnMixFrame;
  end;

{ ======================================================================== }
{ PUBLIC FUNCTIONS (implemented in this file)                              }
{ ======================================================================== }
function  XFadeRingAllocFrames: Integer;
procedure XFadeDebugDumpRing(ADeck: PRingBuffer; ADest: TStrings);


  { ---- Frame bridge: global cdecl thunk procedures ------------------------
    VLC passes opaque (here: the component instance) back to the
    callbacks; the thunks dispatch on it. Pure cdecl function pointers
    without Self - a function of object would add a hidden parameter and
    break the ABI. }
function XFadeBridgeVideoLockThunk(opaque: Pointer;
  planes: PVCBPlanes): Pointer; cdecl;
procedure XFadeBridgeVideoUnlockThunk(opaque: Pointer; picture: Pointer;
  planes: PVCBPlanes); cdecl;
procedure XFadeBridgeVideoDisplayThunk(opaque: Pointer;
  picture: Pointer); cdecl;

implementation

uses
  {$IFDEF HAS_SYNCOBJS}SyncObjs,{$ENDIF}
  Forms;

{ ===================== Ring buffer (lock-free, SPSC) ==================== }

procedure RingInit(var R: TRingBuffer; ACapPower: Integer);
begin
  R.CapFrames := 1 shl ACapPower;
  R.Mask := R.CapFrames - 1;
  GetMem(R.Buf, R.CapFrames * XFADE_CHANNELS * SizeOf(SmallInt));
  if (R.Buf <> NIL) then
    FillChar(R.Buf^, R.CapFrames * XFADE_CHANNELS * SizeOf(SmallInt), 0);
  R.WriteIdx := 0;
  R.ReadIdx := 0;
  R.DroppedFrames := 0;
  R.OverflowCount := 0;
  R.FlushPending := False;
end;

procedure RingFree(var R: TRingBuffer);
begin
  if R.Buf <> NIL then
  begin
    FreeMem(R.Buf);
    R.Buf := NIL;
  end;
end;

{ Called by the PRODUCER only (VLC audio thread) }
function RingWrite(var R: TRingBuffer; Src: PSmallIntArray;
  AFrames: Integer): Integer;
var
  FreeFrames, Chunk, I, Idx: Integer;
begin
  Result := 0;
  if (R.Buf = NIL) or (Src = NIL) or (AFrames <= 0) then Exit;

  FreeFrames := R.CapFrames - (R.WriteIdx - R.ReadIdx);
  if AFrames > FreeFrames then
  begin
    { Overflow: write only the part that fits, discard the rest. We stay
      conservative - the consumer never listens back. }
    Inc(R.DroppedFrames, AFrames - FreeFrames);
    Inc(R.OverflowCount);
    AFrames := FreeFrames;
  end;
  if AFrames <= 0 then Exit;

  Chunk := AFrames;
  for I := 0 to AFrames - 1 do
  begin
    Idx := (R.WriteIdx + I) and R.Mask;
    R.Buf^[Idx * 2]     := Src^[I * 2];
    R.Buf^[Idx * 2 + 1] := Src^[I * 2 + 1];
  end;
  { Publication: InterlockedExchange as compiler/CPU barrier; WriteIdx
    runs monotonically (mod 2^31 > buffer size) }
  InterlockedExchange(R.WriteIdx, R.WriteIdx + Chunk);
  Result := Chunk;
end;

{ Called by the CONSUMER only (mixer thread) }
function RingRead(var R: TRingBuffer; Dst: PSmallIntArray;
  AFrames: Integer): Integer;
var
  Avail, I, Idx: Integer;
begin
  Result := 0;
  if (R.Buf = NIL) or (Dst = NIL) or (AFrames <= 0) then Exit;

  if R.FlushPending then
  begin
    { Flush requested (VLC flush/stop): discard the contents. The
      consumer reads WriteIdx as the atomically published value and
      pulls ReadIdx up to it - leftovers are never played. }
    R.ReadIdx := R.WriteIdx;
    R.FlushPending := False;
  end;

  Avail := R.WriteIdx - R.ReadIdx;
  if Avail > AFrames then Avail := AFrames;

  for I := 0 to Avail - 1 do
  begin
    Idx := (R.ReadIdx + I) and R.Mask;
    Dst^[I * 2]     := R.Buf^[Idx * 2];
    Dst^[I * 2 + 1] := R.Buf^[Idx * 2 + 1];
  end;
  R.ReadIdx := R.ReadIdx + Avail;   { only the consumer writes ReadIdx }
  Result := Avail;
end;

function RingAvailable(const R: TRingBuffer): Integer;
begin
  Result := R.WriteIdx - R.ReadIdx;
end;

{ Read WITHOUT consuming (visuals/debug) - consumer thread only }
procedure RingPeek(var R: TRingBuffer; Dst: PSmallIntArray;
  AFrames: Integer);
var
  I, Idx: Integer;
begin
  if (R.Buf = NIL) or (Dst = NIL) or (AFrames <= 0) then Exit;
  if AFrames > (R.WriteIdx - R.ReadIdx) then
    AFrames := R.WriteIdx - R.ReadIdx;
  for I := 0 to AFrames - 1 do
  begin
    Idx := (R.ReadIdx + I) and R.Mask;
    Dst^[I * 2]     := R.Buf^[Idx * 2];
    Dst^[I * 2 + 1] := R.Buf^[Idx * 2 + 1];
  end;
end;

procedure RingReset(var R: TRingBuffer);
begin
  { Called ONLY while owned by the consumer (mixer stopped) or before
    start - therefore safe }
  R.WriteIdx := 0;
  R.ReadIdx := 0;
  R.FlushPending := False;
  if (R.Buf <> NIL) then
    FillChar(R.Buf^, R.CapFrames * XFADE_CHANNELS * SizeOf(SmallInt), 0);
end;

function XFadeRingAllocFrames: Integer;
begin
  Result := XFADE_RING_FRAMES;
end;

procedure XFadeDebugDumpRing(ADeck: PRingBuffer; ADest: TStrings);
begin
  if (ADeck = NIL) or (ADest = NIL) then Exit;
  ADest.Add(Format('cap=%d avail=%d dropped=%d overflow=%d',
    [ADeck^.CapFrames, RingAvailable(ADeck^),
     ADeck^.DroppedFrames, ADeck^.OverflowCount]));
end;

{ ================ VLC audio callbacks (cdecl) =========================== }
{ Both callbacks receive the address of the per-deck structure
  (PXFadeDeck) as "data". As a result: any number of component
  instances, no singleton limit. }

procedure XFadeAudioPlayCb(data: Pointer; samples: Pointer;
  count: Cardinal; pts: Int64); cdecl; forward;
procedure XFadeAudioPauseCb(data: Pointer; pts: Int64); cdecl; forward;
procedure XFadeAudioResumeCb(data: Pointer; pts: Int64); cdecl; forward;
procedure XFadeAudioFlushCb(data: Pointer; pts: Int64); cdecl; forward;
procedure XFadeAudioDrainCb(data: Pointer); cdecl; forward;

procedure XFadeAudioPlayCb(data: Pointer; samples: Pointer;
  count: Cardinal; pts: Int64);
var
  Deck: PXFadeDeck;
  Frames: Integer;
begin
  Deck := PXFadeDeck(data);
  if (Deck = NIL) then Exit;
  { In libvlc, "count" is the number of samples PER CHANNEL; our frame
    corresponds to one sample pair (stereo) => count = frames }
  Frames := Integer(count);
  if Frames > 0 then
    RingWrite(Deck^.Ring, PSmallIntArray(samples), Frames);
end;

procedure XFadeAudioPauseCb(data: Pointer; pts: Int64);
var
  Deck: PXFadeDeck;
begin
  Deck := PXFadeDeck(data);
  if (Deck = NIL) then Exit;
  Deck^.PausedByVLC := True;
end;

procedure XFadeAudioResumeCb(data: Pointer; pts: Int64);
var
  Deck: PXFadeDeck;
begin
  Deck := PXFadeDeck(data);
  if (Deck = NIL) then Exit;
  Deck^.PausedByVLC := False;
end;

procedure XFadeAudioFlushCb(data: Pointer; pts: Int64);
var
  Deck: PXFadeDeck;
begin
  Deck := PXFadeDeck(data);
  if (Deck = NIL) then Exit;
  { The consumer (mixer) shall drain the ring - pull ReadIdx up to
    WriteIdx, never play stale material }
  Deck^.Ring.FlushPending := True;
end;

procedure XFadeAudioDrainCb(data: Pointer);
var
  Deck: PXFadeDeck;
begin
  Deck := PXFadeDeck(data);
  if (Deck = NIL) then Exit;
  { Remaining data should still be played out: nothing more to do -
    the mixer simply keeps reading until the ring is empty. }

end;

{ ======================= DirectSound init =============================== }

function TPasLibVlcCrossfadePlayer.InitDirectSound: Boolean;
var
  hLib: THandle;
  pProc: TDirectSoundCreateFunc;
  hr: HResult;
  dsbd: TDSBufferDescRec;
  wfx: TWaveFormatExRec;
  I: Integer;
  NotifyArr: array[0..XFADE_NOTIFY_COUNT - 1] of TDSBPositionNotifyRec;
begin
  Result := False;

  if (FDirectSound <> NIL) then
  begin
    Result := True;
    Exit;
  end;

  hLib := LoadLibrary('dsound.dll');
  if (hLib = 0) then Exit;
  try
    @pProc := GetProcAddress(hLib, 'DirectSoundCreate');
    if (@pProc = NIL) then Exit;

    hr := pProc(NIL, FDirectSound, NIL);
    if Failed(hr) or (FDirectSound = NIL) then Exit;

    hr := FDirectSound.SetCooperativeLevel(FHiddenWnd, DSSCL_PRIORITY);
    if Failed(hr) then Exit;

    { Streaming buffer: S16 / 44.1 kHz / stereo; GlobalFocus so our app
      keeps playing while another window has the focus }
    FillChar(wfx, SizeOf(wfx), 0);
    wfx.wFormatTag := WAVE_FORMAT_PCM;
    wfx.nChannels := XFADE_CHANNELS;
    wfx.nSamplesPerSec := XFADE_SAMPLE_RATE;
    wfx.wBitsPerSample := XFADE_BYTES_SAMPLE * 8;
    wfx.nBlockAlign := XFADE_FRAME_BYTES;
    wfx.nAvgBytesPerSec := wfx.nSamplesPerSec * wfx.nBlockAlign;
    wfx.cbSize := 0;

    if FStreamMs < XFADE_MIN_BUFFER_MS then FStreamMs := XFADE_MIN_BUFFER_MS;
    if FStreamMs > XFADE_MAX_BUFFER_MS then FStreamMs := XFADE_MAX_BUFFER_MS;
    FDSBufferSize := (XFADE_SAMPLE_RATE * FStreamMs div 1000)
      * XFADE_FRAME_BYTES;
    FDSBufferSize := (FDSBufferSize div (XFADE_FRAME_BYTES * XFADE_NOTIFY_COUNT))
      * (XFADE_FRAME_BYTES * XFADE_NOTIFY_COUNT);  // evenly divisible

    FillChar(dsbd, SizeOf(dsbd), 0);
    dsbd.dwSize := SizeOf(dsbd);
    dsbd.dwFlags := DSBCAPS_GLOBALFOCUS or DSBCAPS_CTRLVOLUME
      or DSBCAPS_CTRLPOSITIONNOTIFY or DSBCAPS_GETCURRENTPOSITION2;
    dsbd.dwBufferBytes := FDSBufferSize;
    dsbd.lpwfxFormat := @wfx;
    { guid3DAlgorithm stays GUID_NULL via FillChar(..., 0) - in
      Delphi 7, GUID_NULL is not declared in Windows.pas }

    hr := FDirectSound.CreateSoundBuffer(dsbd, FDSBuffer, NIL);
    if Failed(hr) or (FDSBuffer = NIL) then Exit;

    hr := FDSBuffer.QueryInterface(IID_IDirectSoundNotify, FDSNotify);
    if Failed(hr) or (FDSNotify = NIL) then Exit;

    { Set up notification positions + stop event }
    FStopEvent := CreateEvent(NIL, True, False, NIL);
    if (FStopEvent = 0) then Exit;
    for I := 0 to XFADE_NOTIFY_COUNT - 1 do
    begin
      FNotifyEvents[I] := CreateEvent(NIL, False, False, NIL);
      NotifyArr[I].dwOffset := DWORD(FDSBufferSize div XFADE_NOTIFY_COUNT) * DWORD(I);
      NotifyArr[I].hEventNotify := FNotifyEvents[I];
    end;
    hr := FDSNotify.SetNotificationPositions(XFADE_NOTIFY_COUNT, NotifyArr[0]);
    if Failed(hr) then Exit;

    { Initial state }
    FDSWritePos := 0;
    FLastPlayCursor := 0;

    Result := True;
  finally
    if (hLib <> 0) then FreeLibrary(hLib);  { the COM objects keep the DLL alive }
  end;
end;

procedure TPasLibVlcCrossfadePlayer.ShutdownDirectSound;
var
  I: Integer;
begin
  if (FDSBuffer <> NIL) then
  begin
    FDSBuffer.Stop;
    FDSBuffer := NIL;
  end;
  FDSNotify := NIL;
  FDirectSound := NIL;
  for I := 0 to XFADE_NOTIFY_COUNT - 1 do
  begin
    if (FNotifyEvents[I] <> 0) then
    begin
      CloseHandle(FNotifyEvents[I]);
      FNotifyEvents[I] := 0;
    end;
  end;
  if (FStopEvent <> 0) then
  begin
    CloseHandle(FStopEvent);
    FStopEvent := 0;
  end;
end;

{ ======================= Mixer thread ================================== }
{ Core: wait for a notify event, then mix all frames available from both
  ring buffers up to the next notify point, apply the fade ramps, write
  to the DirectSound buffer, fire OnAudioSamples and send a PostMessage
  to the VCL when a ramp ends. }

procedure TXFadeMixerThread.Execute;
begin
  FOwner.MixerRun;
end;

constructor TXFadeMixerThread.Create(AOwner: TPasLibVlcCrossfadePlayer);
begin
  FOwner := AOwner;
  inherited Create(False);
end;

procedure TPasLibVlcCrossfadePlayer.MixerRun;
var
  WaitHandles: array[0..XFADE_NOTIFY_COUNT] of THandle;
  WaitResult: DWORD;
  I: Integer;
  Started: Boolean;
begin
  for I := 0 to XFADE_NOTIFY_COUNT - 1 do
    WaitHandles[I] := FNotifyEvents[I];
  WaitHandles[XFADE_NOTIFY_COUNT] := FStopEvent;
  Started := False;

  while not FShuttingDown do
  begin
    { 1) wait for the next notify point (or thread stop). Before the
       first Play the notifications do not fire - therefore only short
       poll intervals until the first write. }
    WaitResult := WaitForMultipleObjects(XFADE_NOTIFY_COUNT + 1,
      @WaitHandles[0], False, 250);

    if FShuttingDown then Break;
    if (WaitResult = WAIT_TIMEOUT) then
    begin
      { no notify (buffer still running) - nevertheless mix periodically
        (visuals tap and refilling) }
      RefillStreamBuffer;
      if (not Started) and (FDSBuffer <> NIL) then
      begin
        { Kick off looping playback of the streaming buffer }
        if not Failed(FDSBuffer.Play(0, 0, DSBPLAY_LOOPING)) then
          Started := True;
      end;
      Continue;
    end;

    { 2) Refill the DirectSound buffer }
    RefillStreamBuffer;
    if (not Started) and (FDSBuffer <> NIL) then
    begin
      if not Failed(FDSBuffer.Play(0, 0, DSBPLAY_LOOPING)) then
        Started := True;
    end;
  end; { while }
end;

{ Writes as many frames as possible into the streaming buffer.
  Returns the number of frames written. Applies the fade ramps and calls
  OnAudioSamples. From the mixer thread ONLY. }
function TPasLibVlcCrossfadePlayer.RefillStreamBuffer: DWORD;
const
  CHUNK_FRAMES = 1024;
var
  A, B: Integer;                        // deck indices: A=active, B=target
  FreeBytes, PlayCursor, WriteCursor: DWORD;
  FreeFrames, Chunk, Done, TotalWritten: Integer;
  WrittenOnce: Integer;                 // written per loop iteration
  BufA: array[0..CHUNK_FRAMES * 2 - 1] of SmallInt;
  BufB: array[0..CHUNK_FRAMES * 2 - 1] of SmallInt;
  Mix : array[0..CHUNK_FRAMES * 2 - 1] of SmallInt;
  RA, RB, Idx: Integer;
  t, VolA, VolB, V: Double;
begin
  Result := 0;
  if (FDSBuffer = NIL) or FShuttingDown then Exit;

  { --- Determine the free space in the streaming buffer --------------- }
  if Failed(FDSBuffer.GetCurrentPosition(PlayCursor, WriteCursor)) then
    Exit;

  if (FDSWritePos = FLastPlayCursor) and (FDSWritePos = 0) then
    FLastPlayCursor := PlayCursor;              // first start

  { Free space: from the write cursor to the play cursor (ring-wise) }
  FreeBytes := ((PlayCursor + FDSBufferSize - FDSWritePos)
    mod FDSBufferSize);
  if (FreeBytes > DWORD(FDSBufferSize div 2)) then
    FreeBytes := FDSBufferSize div 2;           // gently limited
  FreeFrames := Integer(FreeBytes) div XFADE_FRAME_BYTES;
  FLastPlayCursor := PlayCursor;

  if FreeFrames <= 0 then Exit;

  A := FActiveDeck;
  B := 1 - A;

  TotalWritten := 0;
  while FreeFrames > 0 do
  begin
    Chunk := FreeFrames;
    if Chunk > CHUNK_FRAMES then Chunk := CHUNK_FRAMES;

    { --- Read both decks ------------------------------------------ }

    FillChar(BufA, Chunk * XFADE_FRAME_BYTES, 0);
    FillChar(BufB, Chunk * XFADE_FRAME_BYTES, 0);

    RA := RingRead(FDecks[A].Ring, PSmallIntArray(@BufA[0]), Chunk);
    if (FPhase = xfpCrossfade) and FXFadeStartPending then
      RB := RingRead(FDecks[B].Ring, PSmallIntArray(@BufB[0]), Chunk)
    else
      RB := 0;

    if (RA <= 0) and (RB <= 0) then
    begin
      { No new samples from VLC (e.g. VLC paused after FadeOutAndPause,
        buffer underrun). The DirectSound buffer runs with
        DSBPLAY_LOOPING - if we simply broke out here, it would play the
        last buffer contents in an endless circle (audio loop). Remedy:
        write silence (zeros) into the DirectSound buffer so the ring
        buffer is cleanly overwritten with silence. Mix has already been
        prepared with zeros via FillChar above. }
      if FPausedSilent or (FPhase = xfpPausedHold) then
      begin
        { Pause hold (after FadeOutAndPause): keep pushing silence until
          ResumeWithFadeIn/Resume/Play arrives. The visuals tap does not
          fire (zeros) - see below. }
        Done := Chunk;
      end
      else
      begin
        { Normal underrun: fill the chunk with silence once, then break
          - let no old material reverberate, but do not burn CPU on
          zeros endlessly either. }
        Done := Chunk;
        WrittenOnce := WriteFramesToBuffer(@Mix[0], Done);
        if (WrittenOnce > 0) then
        begin
          TotalWritten := TotalWritten + WrittenOnce;
          FreeFrames := FreeFrames - WrittenOnce;
        end;
        Break;
      end;
    end
    else
    begin
      { --- Apply the fade ramps ------------------------------------- }
      t := 0.0;
      VolA := FMasterVolume;
      VolB := FMasterVolume;
      if FMute or FPausedSilent or (FPhase = xfpPausedHold) then
      begin
        VolA := 0.0;
        VolB := 0.0;
      end;

      case FPhase of
        xfpFadeOutPause, xfpFadeIn:
          begin
            { Ramp progress relative to the ramp length }
            if FFadeLen > 0 then
              t := FFadePos / FFadeLen
            else
              t := 1.0;
            if FPhase = xfpFadeOutPause then
              V := 1.0 - t                       // 1.0 -> 0.0
            else
              V := t;                            // 0.0 -> 1.0
            VolA := VolA * V;
            VolB := VolA;                        // pause ramp applies to both
          end;
        xfpCrossfade:
          begin
            if FFadeLen > 0 then
              t := FFadePos / FFadeLen
            else
              t := 1.0;
            if FCurve = cfcEqualPower then
              begin
                VolA := VolA * Sqrt(1.0 - t);
                VolB := VolB * Sqrt(t);
              end
            else
              begin
                VolA := VolA * (1.0 - t);         // linear (per spec)
                VolB := VolB * t;
              end;
          end;
      end;

      { --- Mix the frames -------------------------------------------- }
      Idx := RA;
      if (RB > Idx) then Idx := RB;
      if (Idx > Chunk) then Idx := Chunk;
      Done := Idx;

      if (FPhase = xfpCrossfade) and FXFadeStartPending then
      begin
        { Track-to-track crossfade: A*(1-t) + B*t (formula per spec) }
        for Idx := 0 to Done - 1 do
        begin
          Mix[Idx * 2]     := SmallInt(Round(
            BufA[Idx * 2]     * VolA + BufB[Idx * 2]     * VolB));
          Mix[Idx * 2 + 1] := SmallInt(Round(
            BufA[Idx * 2 + 1] * VolA + BufB[Idx * 2 + 1] * VolB));
        end;
      end
      else
      begin
        { Normal operation: active deck only (pause ramp applies here) }
        for Idx := 0 to Done - 1 do
        begin
          Mix[Idx * 2]     := SmallInt(Round(BufA[Idx * 2]     * VolA));
          Mix[Idx * 2 + 1] := SmallInt(Round(BufA[Idx * 2 + 1] * VolA));
        end;
      end;

      { --- Mono downmix (feature 2, acmMono) -------------------------- }
      { Mix both channels cleanly to (L + R) div 2 - after the VolA/VolB
        scaling so the loudness stays consistent. Sign-safe: an
        intermediate sum in Integer suffices (S16 values). }
      if (FAudioChannelMode = acmMono) and (Done > 0) then
      begin
        for Idx := 0 to Done - 1 do
        begin
          { Integer division rounds toward zero - (L+R+1) shr 1 averages
            mathematically correctly and stays D7-compatible }
          Mix[Idx * 2]     := SmallInt((Integer(Mix[Idx * 2])
            + Integer(Mix[Idx * 2 + 1]) + 1) shr 1);
          Mix[Idx * 2 + 1] := Mix[Idx * 2];
        end;
      end;

      { --- Update the ramp progress ---------------------------------- }
      if (FPhase <> xfpIdle) and (FFadeLen > 0) then
      begin
        FFadePos := FFadePos + DWORD(Done);
        if (FFadePos >= FFadeLen) then
        begin
          { Ramp finished -> notify the VCL via PostMessage }
          case FPhase of
            xfpFadeOutPause:
              begin
                MixerPostFadeOutDone(A);
                FPhase := xfpPausedHold;   { stay muted until resume }
              end;
            xfpFadeIn:
              begin
                MixerPostFadeInDone(A);
                FPhase := xfpIdle;
              end;
            xfpCrossfade:
              begin
                { Complete the deck change: B becomes active, A stopped }
                FActiveDeck := B;
                FPhase := xfpIdle;
                FXFadeStartPending := False;
                MixerPostCrossfadeDone;
              end;
          end;
        end;
      end;
    end; { else: samples available }

    { --- Visuals tap ------------------------------------------------- }
    { VisualizerEnabled = False saves CPU: do not fire the event at all.
      During the pause hold (silence only) we likewise do not fire -
      there are no real samples anymore. }
    if FVisualizerEnabled and Assigned(FOnAudioSamples) and (Done > 0)
      and (not (FPausedSilent or (FPhase = xfpPausedHold))) then
    begin
      try
        { Event type stays PSmallInt (public API) - the cast from the
          local mix buffer is clean under D7: PSmallInt(@MixBuf[0]) }
        FOnAudioSamples(Self, PSmallInt(@Mix[0]), Done);
      except
        { Visualizer problems must not kill the audio stream }
      end;
    end;

    { --- Frame bridge: update audio levels in the SHM header (part A) }
    { Independent of the visualizer switch - the bridge should always
      deliver levels while it is active. Peak = maximum of the chunk,
      normalized to 0..1. }
    if FFrameBridgeEnabled and (FShmBase <> NIL) and (Done > 0) then
    begin
      BridgeUpdatePeaks(BridgeChunkPeak(@Mix[0], 0, Done),
        BridgeChunkPeak(@Mix[0], 1, Done));
    end;

    { --- Write into the streaming buffer ---------------------------- }
    WrittenOnce := WriteFramesToBuffer(@Mix[0], Done);
    if (WrittenOnce <= 0) then
    begin
      { Could not write anything (unusual) - abort }
      Break;
    end;
    TotalWritten := TotalWritten + WrittenOnce;
    FreeFrames := FreeFrames - WrittenOnce;
  end; { while FreeFrames }

  Result := DWORD(TotalWritten);
end;

{ Writes AFrames frames from AData into the streaming buffer at
  FDSWritePos. Handles wraparound and returns the number of frames
  written. }
function TPasLibVlcCrossfadePlayer.WriteFramesToBuffer(AData: Pointer;
  AFrames: Integer): Integer;
var
  ToWrite: DWORD;
  P1, P2: Pointer;
  B1, B2: DWORD;
begin
  Result := 0;
  if (FDSBuffer = NIL) or (AData = NIL) or (AFrames <= 0) then Exit;

  ToWrite := DWORD(AFrames) * XFADE_FRAME_BYTES;
  if ToWrite > FDSBufferSize then
    ToWrite := FDSBufferSize;

  if Failed(FDSBuffer.Lock(FDSWritePos, ToWrite,
    P1, B1, P2, B2, 0)) then Exit;

  if (B1 > 0) then Move(AData^, P1^, B1);
  if (B2 > 0) then
    Move((PAnsiChar(AData) + B1)^, P2^, B2);

  FDSBuffer.Unlock(P1, B1, P2, B2);

  FDSWritePos := (FDSWritePos + B1 + B2) mod FDSBufferSize;
  Result := Integer((B1 + B2) div XFADE_FRAME_BYTES);
end;

{ ======================= Component life cycle =========================== }

constructor TPasLibVlcCrossfadePlayer.Create(AOwner: TComponent);
var
  I: Integer;
begin
  inherited Create(AOwner);

  FActiveDeck := 0;
  FDeckSwapMode := vsmSwapAtEnd;
  FCrossfadeTimeMs := XFADE_DEFAULT_XFADE_MS;
  FFadeOutTimeMs := XFADE_DEFAULT_FADEOUT_MS;
  FFadeInTimeMs := XFADE_DEFAULT_FADEIN_MS;
  FCurve := cfcLinear;
  FMasterVolume := 1.0;
  FMute := False;
  FStreamMs := XFADE_DEFAULT_BUFFER_MS;

  { Switch defaults: audio/video crossfade on, visualizer off }
  FAudioCrossfadeEnabled := True;
  FVideoCrossfadeEnabled := True;
  FVisualizerEnabled := False;

  { --- feature defaults ----------------------------------------------- }
  FZoomScale := 1.0;
  FZoomRect := Rect(0, 0, 0, 0);
  FZoomPanel := NIL;
  FZoomOriginX := 0;
  FZoomOriginY := 0;
  { Picture control defaults (TODO 2a): neutral, adjust off }
  FAdjustEnabled := False;
  FContrast := 1.0;
  FBrightness := 1.0;
  FHue := 0;
  FSaturation := 1.0;
  FGamma := 1.0;
  FAudioChannelMode := acmStereo;
  FEqualizerEnabled := False;
  FEqualizerPreamp := 0.0;
  FEqHandle := NIL;
  FVideoRotation := 0;
  FMirrorHoriz := False;
  FMirrorVert := False;
  FDeinterlaceMode := '';
  FFilterBlur := False;
  FFilterSharpen := False;
  FFilterSepia := False;
  FFilterEdge := False;
  FFilterGradient := False;
  FFilterNoise := False;
  FFilterPsychedelic := False;
  FFilterPosterize := False;
  FFilterPuzzle := False;
  FFilterWave := False;
  FFilterBlackAndWhite := False;
  FFileCachingMs := 300;
  FNetworkCachingMs := 1000;
  FRestreamEnabled := False;
  FRestreamUrl := '';
  FRestreamLocalDisplay := True;
  FChromecastEnabled := False;
  FChromecastIP := '';
  FAudioDelayMs := 0;
  FSubtitleDelayMs := 0;

  { --- Frame bridge defaults (part A) ------------------------------------- }
  FFrameBridgeEnabled := False;
  FFrameBridgeName := 'Local\PasLibVlcFrameBridge';
  FOnVideoFrame := NIL;
  FShmMapHandle := 0;
  FShmBase := NIL;
  FShmViewSize := 0;
  FShmMaxFrames := 0;
  FBridgeDeck := -1;

  FPhase := xfpIdle;
  FFadePos := 0;
  FFadeLen := 0;
  FPendingDeck := -1;
  FXFadeStartPending := False;
  FPausedSilent := False;

  FDirectSound := NIL;
  FDSBuffer := NIL;
  FDSNotify := NIL;
  FDSBufferSize := 0;
  FDSWritePos := 0;
  FLastPlayCursor := 0;
  for I := 0 to XFADE_NOTIFY_COUNT - 1 do FNotifyEvents[I] := 0;
  FStopEvent := 0;

  FMixer := NIL;
  FHiddenWnd := 0;
  FWindowCreated := False;
  FShuttingDown := False;
  FLibVlcLoaded := False;
  FVideoParent := NIL;

  { Prepare the decks - VLC players at runtime only }
  for I := 0 to 1 do
  begin
    FDecks[I].Owner := Self;
    FDecks[I].DeckIndex := I;
    FDecks[I].Player := NIL;
    RingInit(FDecks[I].Ring, XFADE_RING_POWER);
    FDecks[I].AudioInstalled := False;
    FDecks[I].PausedByVLC := False;
    FDecks[I].LastMrl := '';
    FDecks[I].ActiveFilterKey := '';
  end;

  if not (csDesigning in ComponentState) then
  begin
    { Hidden window for thread-safe PostMessage hand-off }
    FHiddenWnd := AllocateHWnd(WndProc);
    FWindowCreated := (FHiddenWnd <> 0);
  end;
end;

destructor TPasLibVlcCrossfadePlayer.Destroy;
var
  I: Integer;
begin
  FShuttingDown := True;

  { Close the frame bridge cleanly: UnmapViewOfFile + CloseHandle (part A) }
  BridgeClose;
  FFrameBridgeEnabled := False;

  { Release the equalizer resource (feature 2) }
  if (FEqHandle <> NIL) then
  begin
    libvlc_audio_equalizer_release(FEqHandle);
    FEqHandle := NIL;
  end;

  { Stop the mixer }
  if (FMixer <> NIL) then
  begin
    if FStopEvent <> 0 then SetEvent(FStopEvent);
    FMixer.WaitFor;
    FMixer.Free;
    FMixer := NIL;
  end;

  Stop;

  ShutdownDirectSound;

  for I := 0 to 1 do
  begin
    DetachDeckAudio(I);
    RingFree(FDecks[I].Ring);
    if (FDecks[I].Player <> NIL) then
    begin
      if not (csDestroying in FDecks[I].Player.ComponentState) then
      begin
        FDecks[I].Player.Parent := NIL;
        FDecks[I].Player.Free;
      end;
      FDecks[I].Player := NIL;
    end;
  end;


  if FWindowCreated then
  begin
    DeallocateHWnd(FHiddenWnd);
    FHiddenWnd := 0;
    FWindowCreated := False;
  end;

  inherited Destroy;
end;

procedure TPasLibVlcCrossfadePlayer.Loaded;
begin
  inherited Loaded;
  if not (csDesigning in ComponentState) then
  begin
    { Initialize VLC + DirectSound only on demand (Play) }
  end;
end;

procedure TPasLibVlcCrossfadePlayer.Notification(AComponent: TComponent;
  Operation: TOperation);
var
  I: Integer;
begin
  inherited Notification(AComponent, Operation);
  if (Operation = opRemove) then
  begin
    for I := 0 to 1 do
    begin
      if (FDecks[I].Player = AComponent) then
      begin
        DetachDeckAudio(I);
        FDecks[I].Player := NIL;
      end;
    end;
  end;
end;

{ ======================= Deck management ================================ }

function TPasLibVlcCrossfadePlayer.GetDeck(AIndex: Integer): TPasLibVlcPlayer;
begin
  if (AIndex < 0) or (AIndex > 1) then
    raise Exception.CreateFmt(
      'TPasLibVlcCrossfadePlayer: invalid deck index %d', [AIndex]);
  if (FDecks[AIndex].Player = NIL) then
  begin
    if (csDesigning in ComponentState) then
    begin
      Result := NIL;
      Exit;
    end;
    { Lazy creation: VLC does not load audio into VLC itself (we pull the
      samples ourselves via the callbacks). The deck player docks - if
      already set - into the INNER zoom container panel (clipper),
      otherwise it stays invisible (Visible = False) until SetVideoParent
      arrives. TODO 1: the zoom panel scales/moves both decks together;
      the outer FVideoParent clips the overhang. }
    FDecks[AIndex].Player := TPasLibVlcPlayer.Create(NIL);

    FDecks[AIndex].Player.Name := Format('XFDeck%s', [chr(65 + AIndex)]);
    if (FVideoParent <> NIL) then
    begin
      EnsureZoomPanel;   { create the container and dock it into the parent }
      FDecks[AIndex].Player.Parent := FZoomPanel;
      FDecks[AIndex].Player.Align := alClient;
      FDecks[AIndex].Player.Visible := True;
    end
    else
    begin
      { no video window yet: deck stays invisible in the background }
      FDecks[AIndex].Player.Align := alClient;
      FDecks[AIndex].Player.Visible := False;
    end;
  end;
  Result := FDecks[AIndex].Player;
end;

function TPasLibVlcCrossfadePlayer.GetActivePlayer: TPasLibVlcPlayer;
begin
  Result := GetDeck(FActiveDeck);
end;

function TPasLibVlcCrossfadePlayer.GetPendingPlayer: TPasLibVlcPlayer;
begin
  Result := GetDeck(1 - FActiveDeck);
end;

{ Registers the cdecl audio callbacks on the deck's libvlc_media_player.
  user_data = @FDecks[i]  =>  two independent decks per instance,
  any number of instances. }
procedure TPasLibVlcCrossfadePlayer.AttachDeckAudio(ADeck: Integer);
var
  P: TPasLibVlcPlayer;
begin
  if (ADeck < 0) or (ADeck > 1) then Exit;
  P := GetDeck(ADeck);
  if (P = NIL) then Exit;
  if FDecks[ADeck].AudioInstalled then Exit;

  { The VLC library is loaded after the first GetPlayerHandle; force it
    here to be safe }
  P.GetPlayerHandle();
  if (P.GetPlayerHandle() = NIL) then Exit;

  { Pin the format: S16N / 44.1 kHz / 2 channels }
  libvlc_audio_set_format(P.GetPlayerHandle(),
    PAnsiChar(XFADE_VLC_AUDIO_FMT), XFADE_SAMPLE_RATE, XFADE_CHANNELS);

  libvlc_audio_set_callbacks(P.GetPlayerHandle(),
    XFadeAudioPlayCb, XFadeAudioPauseCb, XFadeAudioResumeCb,
    XFadeAudioFlushCb, XFadeAudioDrainCb, @FDecks[ADeck]);

  FDecks[ADeck].AudioInstalled := True;
end;

procedure TPasLibVlcCrossfadePlayer.DetachDeckAudio(ADeck: Integer);
var
  P: TPasLibVlcPlayer;
begin
  if (ADeck < 0) or (ADeck > 1) then Exit;
  if not FDecks[ADeck].AudioInstalled then Exit;
  P := FDecks[ADeck].Player;
if (P = NIL) or (csDestroying in P.ComponentState) or FShuttingDown then
  begin
    FDecks[ADeck].AudioInstalled := False;
    Exit;
  end;
  if (P.GetPlayerHandle() <> NIL) then
  begin
    libvlc_audio_set_callbacks(P.GetPlayerHandle(),
      NIL, NIL, NIL, NIL, NIL, NIL);
  end;
  FDecks[ADeck].AudioInstalled := False;
end;

{ ======================= Transport ====================================== }

procedure TPasLibVlcCrossfadePlayer.Play(const AMrl: WideString);
begin
  PlayOnDeck(FActiveDeck, AMrl);
end;

procedure TPasLibVlcCrossfadePlayer.PlayOnDeck(ADeck: Integer;
  const AMrl: WideString);
var
  OptList: TStringList;
  Options: array of WideString;
  I, OptCount: Integer;
  TargetPlayer: TPasLibVlcPlayer;
begin
  if (csDesigning in ComponentState) then Exit;
  if (ADeck < 0) or (ADeck > 1) then Exit;

  { First make sure startup is done: mixer + DirectSound }
  EnsureRuntime;

  { TODO 2b fix (VLC 3.x): --video-filter only works if it was present
    at libvlc_new. RecreateDeckIfFilterChanged compares the filter key,
    destroys the deck player on change and recreates it NEW -
    SyncDeckFilterStartOptions runs there BEFORE any GetPlayerHandle()
    (libvlc_new) is called. Only afterwards may audio callbacks be
    registered (AttachDeckAudio calls GetPlayerHandle itself!). }
  RecreateDeckIfFilterChanged(ADeck);

  AttachDeckAudio(ADeck);
  RingReset(FDecks[ADeck].Ring);
  FDecks[ADeck].LastMrl := AMrl;
  FDecks[ADeck].PausedByVLC := False;

  if (ADeck = FActiveDeck) then
  begin
    { Fresh start on the active deck: reset the ramps }
    FPhase := xfpIdle;
    FFadePos := 0;
    FFadeLen := 0;
    FPausedSilent := False;
    { If the active deck was recreated because of a filter change, it now
      sits BEHIND the old deck window in the FZoomPanel: always bring the
      new deck to the front, otherwise the wrong one stays (in)visible. }
    ShowVideoDeck(ADeck);
  end;

  { Pass the options (filters, rotation, deinterlace, caching,
    restream, Chromecast) to Play() as an open array - the player
  forwards them to the medium as libvlc_media_add_option }
  OptList := TStringList.Create;
  try
    BuildMediaOptions(OptList);
    OptCount := OptList.Count;
    SetLength(Options, OptCount);
    for I := 0 to OptCount - 1 do
      Options[I] := OptList.Strings[I];
  finally
    OptList.Free;
  end;

  TargetPlayer := GetDeck(ADeck);
  if (OptCount > 0) then
    TargetPlayer.Play(AMrl, Options)
  else
    TargetPlayer.Play(AMrl);

  { After the start: set audio channel, equalizer and DVD input live
    (filters/caching are already in the options) }
  ApplyAudioChannelToDeck(ADeck);
  if FEqualizerEnabled then
    ApplyEqualizerToDeck(ADeck);
  if FFilterBlackAndWhite then
    ApplyBlackAndWhiteLive;
  { Picture controls (TODO 2a) live on the freshly started deck }
  if FAdjustEnabled then
    ApplyVideoAdjustToDeck(ADeck);
  { Zoom state persists: the container panel sits above both decks and
    keeps its SetBounds layout independently of the deck change. }
  if (FZoomScale > 1.0) then
    ApplyZoomPanelLayout;
  { Enable mouse/keyboard input for DVD/BD menus }
  if (TargetPlayer.GetPlayerHandle() <> NIL) then
  begin
    if Assigned(libvlc_video_set_mouse_input) then
      libvlc_video_set_mouse_input(TargetPlayer.GetPlayerHandle(), 1);
    if Assigned(libvlc_video_set_key_input) then
      libvlc_video_set_key_input(TargetPlayer.GetPlayerHandle(), 1);
  end;

  { --- Frame bridge (part A): video callbacks + RV32 format on the deck -- }
  if FFrameBridgeEnabled and (TargetPlayer.GetPlayerHandle() <> NIL) then
  begin
    EnsureBridgeOnDeck(ADeck);
  end;
end;

{ Attach the bridge video callbacks to a deck: VLC then renders as RV32
  (RGBA32) directly into our SHM plane. Must be set before playing -
  PlayOnDeck and CrossfadeTo call this. }
procedure TPasLibVlcCrossfadePlayer.EnsureBridgeOnDeck(ADeck: Integer);
var
  P: TPasLibVlcPlayer;
  H: libvlc_media_player_t_ptr;
  Hdr: PFrameBridgeHeader;
begin
  if MsgCheckInvalid(ADeck) then Exit;
  P := FDecks[ADeck].Player;
  if (P = NIL) then Exit;
  H := P.GetPlayerHandle();
  if (H = NIL) then Exit;

  { Make sure the SHM exists (in case it was enabled before the first play) }
  if (FShmBase = NIL) then BridgeOpen;
  if (FShmBase = NIL) then Exit;
  Hdr := PFrameBridgeHeader(FShmBase);

  { RGBA32 matching the header: chroma RV32, size from the header,
    pitch = stride. VLC requests the callbacks before the play start. }
  libvlc_video_set_format(H, 'RV32',
    LongWord(Hdr^.Width), LongWord(Hdr^.Height),
    LongWord(Hdr^.Stride));

  { Callbacks: lock/unlock/display, opaque = Self (free choice, we do
    not evaluate it - the methods access the fields directly) }
  libvlc_video_set_callbacks(H,
    XFadeBridgeVideoLockThunk, XFadeBridgeVideoUnlockThunk,
    XFadeBridgeVideoDisplayThunk, Pointer(Self));

  FBridgeDeck := ADeck;
end;

{ Free cdecl trampolines for libvlc_video_set_callbacks: VLC hands back
  the opaque pointer - here Self - and the class methods are called with
  the object. D7-safe: no closure, only classic function/procedure of
  object addresses via @. }
function XFadeBridgeVideoLockThunk(opaque: Pointer;
  planes: PVCBPlanes): Pointer; cdecl;
var
  Obj: TPasLibVlcCrossfadePlayer;
begin
  Result := NIL;
  if (opaque = NIL) then Exit;
  Obj := TPasLibVlcCrossfadePlayer(opaque);
  Result := Obj.BridgeVideoLock(opaque, planes);
end;

procedure XFadeBridgeVideoUnlockThunk(opaque: Pointer; picture: Pointer;
  planes: PVCBPlanes); cdecl;
var
  Obj: TPasLibVlcCrossfadePlayer;
begin
  if (opaque = NIL) then Exit;
  Obj := TPasLibVlcCrossfadePlayer(opaque);
  Obj.BridgeVideoUnlock(opaque, picture, planes);
end;

procedure XFadeBridgeVideoDisplayThunk(opaque: Pointer;
  picture: Pointer); cdecl;
var
  Obj: TPasLibVlcCrossfadePlayer;
begin
  if (opaque = NIL) then Exit;
  Obj := TPasLibVlcCrossfadePlayer(opaque);
  Obj.BridgeVideoDisplay(opaque, picture);
end;

procedure TPasLibVlcCrossfadePlayer.EnsureRuntime;
begin
  if (csDesigning in ComponentState) then Exit;
  if (FMixer <> NIL) then Exit;

  if not InitDirectSound then
  begin
    { Without DirectSound the component runs in silent fallback: the
      mixer keeps working (the visuals tap stays active), only the
      output is muted. Report the error once. }
    if Assigned(FOnDeckError) then
      FOnDeckError(Self, -1, 'DirectSound init failed - running silent');
  end;

  FMixer := TXFadeMixerThread.Create(Self);
end;

procedure TPasLibVlcCrossfadePlayer.FadeOutAndPause;
begin
  if (csDesigning in ComponentState) then Exit;
  EnsureRuntime;
  if (FPhase = xfpCrossfade) then
  begin
    { A crossfade is running: aborting the ramp and soft-pausing the
      target pair directly gets messy - we abort cleanly instead }
    FPhase := xfpIdle;
    FXFadeStartPending := False;
  end;
  if (FPhase = xfpPausedHold) then Exit;   { already paused (muted) }
  if (FPhase <> xfpIdle) then Exit;

  FFadeLen := (XFADE_SAMPLE_RATE * FFadeOutTimeMs) div 1000;
  if FFadeLen = 0 then FFadeLen := 1;
  FFadePos := 0;
  FPhase := xfpFadeOutPause;
  { VLC keeps playing for now; the mixer thread reports via PostMessage
    when the ramp reaches 0.0 - only THEN is .Pause() executed on the
    VCL thread (HandleFadeOutDone) and the phase switched to
    xfpPausedHold: silence instead of a looping afterglow. }
end;

procedure TPasLibVlcCrossfadePlayer.ResumeWithFadeIn;
begin
  if (csDesigning in ComponentState) then Exit;
  EnsureRuntime;
  if (FPhase <> xfpIdle) and (FPhase <> xfpPausedHold) then Exit;

  FFadeLen := (XFADE_SAMPLE_RATE * FFadeInTimeMs) div 1000;
  if FFadeLen = 0 then FFadeLen := 1;
  FFadePos := 0;
  FPhase := xfpFadeIn;
  FPausedSilent := False;   { dissolve the pause hold }
  GetActivePlayer.Resume();
end;

procedure TPasLibVlcCrossfadePlayer.Pause;
begin
  if (csDesigning in ComponentState) then Exit;
  FPhase := xfpIdle;
  FPausedSilent := False;
  GetActivePlayer.Pause();
end;

procedure TPasLibVlcCrossfadePlayer.Resume;
begin
  if (csDesigning in ComponentState) then Exit;
  FPhase := xfpIdle;
  FPausedSilent := False;
  GetActivePlayer.Resume();
end;

procedure TPasLibVlcCrossfadePlayer.Stop;
var
  I: Integer;
begin
  if (csDesigning in ComponentState) then Exit;
  FPhase := xfpIdle;
  FPausedSilent := False;
  FFadePos := 0;
  FFadeLen := 0;
  FXFadeStartPending := False;
  for I := 0 to 1 do
  begin
    if (FDecks[I].Player <> NIL) then
    begin
      DetachDeckAudio(I);
      FDecks[I].Player.Stop();
      RingReset(FDecks[I].Ring);
    end;
  end;
end;

procedure TPasLibVlcCrossfadePlayer.CrossfadeTo(const ANextMrl: WideString);
var
  B: Integer;
  OptList: TStringList;
  Options: array of WideString;
  I, OptCount: Integer;
  TargetPlayer: TPasLibVlcPlayer;
begin
  if (csDesigning in ComponentState) then Exit;
  EnsureRuntime;

  B := 1 - FActiveDeck;

  { Prepare the target deck: drain the ring, attach audio, then start.
    TODO 2b fix (VLC 3.x): FIRST check the filter key and recreate the
    target deck NEW if the filter list changed (StartOptions only take
    effect at libvlc_new) - only THEN may audio callbacks be registered,
    because AttachDeckAudio calls GetPlayerHandle() and thus
    libvlc_new. }
  RecreateDeckIfFilterChanged(B);

  RingReset(FDecks[B].Ring);
  AttachDeckAudio(B);
  FDecks[B].LastMrl := ANextMrl;
  FDecks[B].PausedByVLC := False;

  { Pass the options (filters/rotation/deinterlace/caching/restream/
    Chromecast) to the crossfade target as well }
  OptList := TStringList.Create;
  try
    BuildMediaOptions(OptList);
    OptCount := OptList.Count;
    SetLength(Options, OptCount);
    for I := 0 to OptCount - 1 do
      Options[I] := OptList.Strings[I];
  finally
    OptList.Free;
  end;

  if (not FAudioCrossfadeEnabled) then
  begin
    { Hard switch without an audio ramp: stop the old deck immediately,
      start the new deck directly - volume unchanged }
    if (FDecks[FActiveDeck].Player <> NIL) then
      FDecks[FActiveDeck].Player.Stop();
    RingReset(FDecks[FActiveDeck].Ring);
    DetachDeckAudio(FActiveDeck);
    FActiveDeck := B;
    FPhase := xfpIdle;
    FPausedSilent := False;
    FXFadeStartPending := False;
    FFadePos := 0;
    FFadeLen := 0;
    TargetPlayer := GetDeck(B);
    if (OptCount > 0) then
      TargetPlayer.Play(ANextMrl, Options)
    else
      TargetPlayer.Play(ANextMrl);
    ApplyAudioChannelToDeck(B);
    if FEqualizerEnabled then
      ApplyEqualizerToDeck(B);
    if FAdjustEnabled then
      ApplyVideoAdjustToDeck(B);
    if (FZoomScale > 1.0) then
      ApplyZoomPanelLayout;
    if (FVideoCrossfadeEnabled) then
      ShowVideoDeck(B);          { hard video switch }
    Exit;
  end;

  FFadeLen := (XFADE_SAMPLE_RATE * FCrossfadeTimeMs) div 1000;
  if FFadeLen = 0 then FFadeLen := 1;
  FFadePos := 0;
  FPhase := xfpCrossfade;
  FPausedSilent := False;       { any running pause hold is dissolved }
  FXFadeStartPending := True;   { mixes A*(1-t) + B*t }
  FPendingDeck := B;

  TargetPlayer := GetDeck(B);
  if (OptCount > 0) then
    TargetPlayer.Play(ANextMrl, Options)
  else
    TargetPlayer.Play(ANextMrl);

  { After the start: set channel/EQ/picture controls/zoom on the target deck }
  ApplyAudioChannelToDeck(B);
  if FEqualizerEnabled then
    ApplyEqualizerToDeck(B);
  if FAdjustEnabled then
    ApplyVideoAdjustToDeck(B);
  if (FZoomScale > 1.0) then
    ApplyZoomPanelLayout;

  { Alpha ramp for the video overlay, if desired AND video crossfade is
    on - otherwise the video simply stays until the swap at the end
    (vsmSwapAtEnd) or the hard switch comes }
  if (FDeckSwapMode = vsmAlphaBlend) and FVideoCrossfadeEnabled then
    ShowVideoDeck(FActiveDeck);   { the old deck stays in front for now }
end;

{ ======================= Queries ========================================== }

function TPasLibVlcCrossfadePlayer.IsPlaying: Boolean;
var
  P: TPasLibVlcPlayer;
begin
  P := GetActivePlayer;
  if (P = NIL) then
  begin
    Result := False;
    Exit;
  end;
  Result := P.IsPlay();
end;

function TPasLibVlcCrossfadePlayer.IsPaused: Boolean;
var
  P: TPasLibVlcPlayer;
begin
  P := GetActivePlayer;
  if (P = NIL) then
  begin
    Result := False;
    Exit;
  end;
  Result := P.IsPause();
end;

function TPasLibVlcCrossfadePlayer.IsCrossfading: Boolean;
begin
  Result := (FPhase = xfpCrossfade);
end;

function TPasLibVlcCrossfadePlayer.ActiveDeckIndex: Integer;
begin
  Result := FActiveDeck;
end;

function TPasLibVlcCrossfadePlayer.GetState: TXFadeState;
begin
  if (FPhase = xfpCrossfade) then
    Result := xfsCrossfading
  else if (FPhase = xfpFadeOutPause) then
    Result := xfsPausing
  else if (FPhase = xfpPausedHold) then
    Result := xfsPaused
  else if IsPaused then
    Result := xfsPaused
  else if IsPlaying then
    Result := xfsPlaying
  else
    Result := xfsStopped;
end;

function TPasLibVlcCrossfadePlayer.GetMediaTime(ADeck: Integer): Int64;
var
  P: TPasLibVlcPlayer;
begin
  Result := 0;
  if (ADeck < 0) or (ADeck > 1) then Exit;
  P := GetDeck(ADeck);
  if (P = NIL) then Exit;
  Result := P.GetVideoPosInMs();
end;

function TPasLibVlcCrossfadePlayer.GetMediaLength(ADeck: Integer): Int64;
var
  P: TPasLibVlcPlayer;
begin
  Result := 0;
  if (ADeck < 0) or (ADeck > 1) then Exit;
  P := GetDeck(ADeck);
  if (P = NIL) then Exit;
  Result := P.GetVideoLenInMs();
end;

function TPasLibVlcCrossfadePlayer.GetDeckMrl(ADeck: Integer): WideString;
begin
  if (ADeck < 0) or (ADeck > 1) then
  begin
    Result := '';
    Exit;
  end;
  Result := FDecks[ADeck].LastMrl;
end;

function TPasLibVlcCrossfadePlayer.OverflowCount(ADeck: Integer): Integer;
begin
  if (ADeck < 0) or (ADeck > 1) then
  begin
    Result := -1;
    Exit;
  end;
  Result := FDecks[ADeck].Ring.OverflowCount;
end;

{ ======================= Video window ==================================== }

procedure TPasLibVlcCrossfadePlayer.SetVideoParent(AParent: TWinControl);
var
  I: Integer;
begin
  { Remember the video parent - also for decks created lazily later }
  FVideoParent := AParent;

  if (AParent <> NIL) then
  begin
    { TODO 1: create/dock the container panel BEFORE the decks are pulled
      into it. Apply the zoom layout (if active). }
    EnsureZoomPanel;
    ApplyZoomPanelLayout;
  end
  else
  begin
    { Parent gone: unhook the container, park the decks invisibly }
    if (FZoomPanel <> NIL) then
      FZoomPanel.Parent := NIL;
  end;

  for I := 0 to 1 do
  begin
    if (FDecks[I].Player <> NIL) then
    begin
      if (AParent <> NIL) then
      begin
        { Decks into the container (not directly into the parent) }
        FDecks[I].Player.Parent := FZoomPanel;
        FDecks[I].Player.Align := alClient;
        FDecks[I].Player.Visible := True;
      end
      else
        FDecks[I].Player.Visible := False;
    end;
  end;

  if (AParent <> NIL) then
    ShowVideoDeck(FActiveDeck);   { bring the active deck to the front }
end;

procedure TPasLibVlcCrossfadePlayer.ShowVideoDeck(ADeck: Integer);
begin
  if (ADeck < 0) or (ADeck > 1) then Exit;
  if (FDecks[ADeck].Player <> NIL) then
    FDecks[ADeck].Player.BringToFront;
end;

{ ======================= Setter ========================================== }

procedure TPasLibVlcCrossfadePlayer.SetMasterVolume(const Value: Double);
begin
  if (Value < 0.0) then
    FMasterVolume := 0.0
  else if (Value > 1.0) then
    FMasterVolume := 1.0
  else
    FMasterVolume := Value;
end;

procedure TPasLibVlcCrossfadePlayer.SetMute(const Value: Boolean);
begin
  FMute := Value;
end;

procedure TPasLibVlcCrossfadePlayer.SetStreamBufferMs(const Value: DWORD);
begin
  if (FMixer = NIL) then
    FStreamMs := Value;   { no longer changeable after InitDirectSound }
end;

procedure TPasLibVlcCrossfadePlayer.SetCurve(const Value: TCrossfadeCurve);
begin
  FCurve := Value;
end;

procedure TPasLibVlcCrossfadePlayer.SetCrossfadeTimeMs(const Value: DWORD);
begin
  FCrossfadeTimeMs := Value;
end;

procedure TPasLibVlcCrossfadePlayer.SetFadeOutTimeMs(const Value: DWORD);
begin
  FFadeOutTimeMs := Value;
end;

procedure TPasLibVlcCrossfadePlayer.SetFadeInTimeMs(const Value: DWORD);
begin
  FFadeInTimeMs := Value;
end;

procedure TPasLibVlcCrossfadePlayer.SetVideoSwapMode(const Value: TVideoSwapMode);
begin
  FDeckSwapMode := Value;
end;

procedure TPasLibVlcCrossfadePlayer.SetAudioCrossfadeEnabled(
  const Value: Boolean);
begin
  FAudioCrossfadeEnabled := Value;
end;

procedure TPasLibVlcCrossfadePlayer.SetVideoCrossfadeEnabled(
  const Value: Boolean);
begin
  FVideoCrossfadeEnabled := Value;
end;

procedure TPasLibVlcCrossfadePlayer.SetVisualizerEnabled(
  const Value: Boolean);
begin
  FVisualizerEnabled := Value;
end;

{ ======================= Mixer -> VCL bridge ============================= }
{ These methods are called on the MIXER THREAD. They only use
  PostMessage - that makes the hand-off thread-safe; the actual work is
  done by the VCL side (WndProc). }

procedure TPasLibVlcCrossfadePlayer.MixerPostFadeOutDone(ADeck: Integer);
begin
  if (FHiddenWnd <> 0) then
    PostMessage(FHiddenWnd, WM_XFADE_FADEOUT_DONE, ADeck, 0);
end;

procedure TPasLibVlcCrossfadePlayer.MixerPostFadeInDone(ADeck: Integer);
begin
  if (FHiddenWnd <> 0) then
    PostMessage(FHiddenWnd, WM_XFADE_FADEIN_DONE, ADeck, 0);
end;

procedure TPasLibVlcCrossfadePlayer.MixerPostCrossfadeDone;
begin
  if (FHiddenWnd <> 0) then
    PostMessage(FHiddenWnd, WM_XFADE_XFADE_DONE, FActiveDeck, 0);
end;

procedure TPasLibVlcCrossfadePlayer.MixerPostAlphaStep(AAlpha: Integer);
begin
  if (FHiddenWnd <> 0) then
    PostMessage(FHiddenWnd, WM_XFADE_ALPHA_STEP, AAlpha, 0);
end;

procedure TPasLibVlcCrossfadePlayer.MixerRaiseDeckError(ADeck: Integer;
  const AMrl: WideString);
begin
  { Errors are reported asynchronously: OnDeckError runs on the VCL
    thread. LPARAM = -1 marks an error message as opposed to fade-done }
  if (FHiddenWnd <> 0) then
    PostMessage(FHiddenWnd, WM_XFADE_FADEOUT_DONE, ADeck, LPARAM(-1));
end;

{ Called by the mixer as soon as the target deck delivers samples for
  the first time during a crossfade (also via PostMessage, simplified
  here and covered by the alpha stepping). }
procedure TPasLibVlcCrossfadePlayer.MixerCrossfadeTargetReady(ADeck: Integer);
begin
  { no-op: alpha handling happens in RefillStreamBuffer }
end;

{ ======================= VCL side ======================================== }

procedure TPasLibVlcCrossfadePlayer.WndProc(var Msg: TMessage);
begin
  if (Msg.Msg = WM_XFADE_FADEOUT_DONE) then
  begin
    HandleFadeOutDone(Integer(Msg.wParam));
    Msg.Result := 0;
  end
  else if (Msg.Msg = WM_XFADE_FADEIN_DONE) then
  begin
    HandleFadeInDone(Integer(Msg.wParam));
    Msg.Result := 0;
  end
  else if (Msg.Msg = WM_XFADE_XFADE_DONE) then
  begin
    HandleCrossfadeDone;
    Msg.Result := 0;
  end
  else if (Msg.Msg = WM_XFADE_ALPHA_STEP) then
  begin
    HandleAlphaStep(Integer(Msg.wParam));
    Msg.Result := 0;
  end
  else
    Msg.Result := DefWindowProc(FHiddenWnd, Msg.Msg, Msg.wParam, Msg.lParam);
end;

{ The fade-out ramp reached 0.0 (VCL thread):
  now - and only now - pause VLC. }
procedure TPasLibVlcCrossfadePlayer.HandleFadeOutDone(ADeck: Integer);
begin
  if (MsgCheckInvalid(ADeck)) then Exit;
  GetDeck(ADeck).Pause();
  { Drain the ring: do not leave old leftover samples around after the
    pause, otherwise they would start playing immediately on resume }
  RingReset(FDecks[ADeck].Ring);
  FPhase := xfpPausedHold;   { mixer stays muted (VolA = 0) + writes
                               silence into the DS buffer, no reverberation }
  FPausedSilent := True;
  FFadePos := 0;
  FFadeLen := 0;
  if Assigned(FOnFadeOutDone) then
    FOnFadeOutDone(Self, ADeck);
end;

procedure TPasLibVlcCrossfadePlayer.HandleFadeInDone(ADeck: Integer);
begin
  if (MsgCheckInvalid(ADeck)) then Exit;
  FPhase := xfpIdle;
  FFadePos := 0;
  FFadeLen := 0;
  if Assigned(FOnFadeInDone) then
    FOnFadeInDone(Self, ADeck);
end;

{ Crossfade finished (VCL thread):
  - stop the old deck
  - finish the video swap/alpha
  - fire the event }
procedure TPasLibVlcCrossfadePlayer.HandleCrossfadeDone;
var
  OldDeck: Integer;
begin
  OldDeck := 1 - FActiveDeck;
  if (FDecks[OldDeck].Player <> NIL) then
    FDecks[OldDeck].Player.Stop();
  RingReset(FDecks[OldDeck].Ring);
  DetachDeckAudio(OldDeck);

  if (FDeckSwapMode in [vsmSwapAtEnd, vsmAlphaBlend]) and FVideoCrossfadeEnabled then
    ShowVideoDeck(FActiveDeck);

  if Assigned(FOnCrossfadeDone) then
    FOnCrossfadeDone(Self, FActiveDeck);
end;

procedure TPasLibVlcCrossfadePlayer.HandleAlphaStep(AAlpha: Integer);
var
  NewDeck: Integer;
begin
  { Alpha 0..255 for the TARGET deck's video (vsmAlphaBlend only) }
  if (FDeckSwapMode <> vsmAlphaBlend) or (not FVideoCrossfadeEnabled) then Exit;
  NewDeck := 1 - FActiveDeck;
  if (FDecks[NewDeck].Player <> NIL) then
  begin
    SetWindowLong(FDecks[NewDeck].Player.Handle, GWL_EXSTYLE,
      GetWindowLong(FDecks[NewDeck].Player.Handle, GWL_EXSTYLE)
        or WS_EX_LAYERED);
    SetLayeredWindowAttributes(FDecks[NewDeck].Player.Handle, 0,
      AAlpha, LWA_ALPHA);
  end;
end;

function TPasLibVlcCrossfadePlayer.MsgCheckInvalid(ADeck: Integer): Boolean;
begin
  Result := (ADeck < 0) or (ADeck > 1);
end;

{ ======================================================================== }
{ FEATURES: zoom, audio channels, equalizer, video filters, overlays,  }
{ navigation, caching/restream/Chromecast                                  }
{ ======================================================================== }

{ ---------------------- shared helpers ---------------------------------- }

{ Get a deck's active video size in pixels. First via libvlc_video_get_
  size from the player handle; as long as no video has been parsed yet,
  the size of the video parent window is used. }
function TPasLibVlcCrossfadePlayer.GetDeckVideoSize(ADeck: Integer;
  var VW, VH: Integer): Boolean;
var
  P: TPasLibVlcPlayer;
  PW, PH: LongWord;
begin
  Result := False;
  VW := 0;
  VH := 0;
  if MsgCheckInvalid(ADeck) then Exit;
  P := FDecks[ADeck].Player;
  if (P = NIL) then Exit;

  if (P.GetPlayerHandle() <> NIL) then
  begin
    if (libvlc_video_get_size(P.GetPlayerHandle(), 0, PW, PH) = 0)
      and (PW > 0) and (PH > 0) then
    begin
      VW := Integer(PW);
      VH := Integer(PH);
      Result := True;
      Exit;
    end;
  end;

  { Fallback: video parent bounds (decoder does not deliver a size yet) }
  if (FVideoParent <> NIL) then
  begin
    VW := FVideoParent.Width;
    VH := FVideoParent.Height;
    if (VW > 0) and (VH > 0) then
      Result := True;
  end;
end;

{ (Crop geometry is dropped: zoom now runs through the inner container
  panel, no longer through libvlc_video_set_crop_geometry.) }

{ Collect the options that must be set when loading a medium via
  libvlc_media_add_option (or TPasLibVlcMedia.AddOption -> calls exactly
  this API): video filter string, rotation, deinterlace, caching,
  restream, Chromecast. }
procedure TPasLibVlcCrossfadePlayer.BuildMediaOptions(AOptions: TStrings);
var
  FilterList: string;
  Filter: string;
begin
  if (AOptions = NIL) then Exit;
  AOptions.Clear;

  { ---- :video-filter=... (feature 3) ---------------------------------- }
  FilterList := '';
  if FFilterBlur then
    FilterList := AppendFilterName(FilterList, 'blur');
  if FFilterSharpen then
    FilterList := AppendFilterName(FilterList, 'sharpen');
  if FFilterSepia then
    FilterList := AppendFilterName(FilterList, 'sepia');
  if FFilterEdge then
    FilterList := AppendFilterName(FilterList, 'edge');
  if FFilterGradient then
    FilterList := AppendFilterName(FilterList, 'gradient');
  if FFilterNoise then
    FilterList := AppendFilterName(FilterList, 'noise');
  if FFilterPsychedelic then
    FilterList := AppendFilterName(FilterList, 'psychedelic');
  if FFilterPosterize then
    FilterList := AppendFilterName(FilterList, 'posterize');
  if FFilterPuzzle then
    FilterList := AppendFilterName(FilterList, 'puzzle');
  if FFilterWave then
    FilterList := AppendFilterName(FilterList, 'wave');
  if (FVideoRotation <> 0) or FMirrorHoriz or FMirrorVert then
  begin
    { Rotation/mirroring runs on the VLC side via the transform filter }
    FilterList := AppendFilterName(FilterList, 'transform');
  end;

  if (FilterList <> '') then
    AOptions.Add(':video-filter=' + FilterList);

  { ---- :transform-type=... (rotation/mirror) -------------------------- }
  Filter := '';
  if (FVideoRotation = 90) then Filter := '90'
  else if (FVideoRotation = 180) then Filter := '180'
  else if (FVideoRotation = 270) then Filter := '270';
  if FMirrorHoriz then Filter := 'hflip'
  else if FMirrorVert then Filter := 'vflip';
  if ((FVideoRotation <> 0) or FMirrorHoriz or FMirrorVert)
    and (Filter <> '') then
    AOptions.Add(':transform-type=' + Filter);

  { ---- :deinterlace=... (feature 3) ------------------------------------ }
  if (FDeinterlaceMode <> '') then
    AOptions.Add(':deinterlace=1:deinterlace-module=' + FDeinterlaceMode);

  { ---- Caching (feature 6) ---------------------------------------------- }
  if (FFileCachingMs > 0) then
    AOptions.Add(':file-caching=' + IntToStr(FFileCachingMs));
  if (FNetworkCachingMs > 0) then
    AOptions.Add(':network-caching=' + IntToStr(FNetworkCachingMs));

  { ---- Chromecast (feature 6) -------------------------------------------- }
  if FChromecastEnabled and (FChromecastIP <> '') then
  begin
    AOptions.Add(':sout=#chromecast{ip=' + FChromecastIP + '}');
    AOptions.Add(':demux-filter=demux_chromecast');
  end
  else if FRestreamEnabled and (FRestreamUrl <> '') then
  begin
    { Live restreaming: duplicate forwards the stream in parallel to
      display (if desired) and to the sout URL }
    if FRestreamLocalDisplay then
      AOptions.Add(':sout=#duplicate{dst=display,dst=' + FRestreamUrl + '}')
    else
      AOptions.Add(':sout=#duplicate{dst=' + FRestreamUrl + '}');
  end;
end;

{ Appends AName to AList separated by ':' (VLC filter list). }
function TPasLibVlcCrossfadePlayer.AppendFilterName(const AList,
  AName: string): string;
begin
  if (AList = '') then
    Result := AName
  else
    Result := AList + ':' + AName;
end;

{ Apply AudioChannelMode live to a deck. acmMono is NOT passed to VLC
  (the mixer does the downmix), all other modes via
  libvlc_audio_set_channel. The channel value is assigned as a variable
  of the binding type (no direct integer cast) so the unit compiles
  cleanly both under D7 (type = -1..5) and XE+ (enum). }
procedure TPasLibVlcCrossfadePlayer.ApplyAudioChannelToDeck(ADeck: Integer);
var
  P: TPasLibVlcPlayer;
  Chan: libvlc_audio_output_channel_t;
begin
  if MsgCheckInvalid(ADeck) then Exit;
  P := FDecks[ADeck].Player;
  if (P = NIL) or (P.GetPlayerHandle() = NIL) then Exit;

  case FAudioChannelMode of
    acmStereo:        Chan := libvlc_AudioChannel_Stereo;
    acmReverseStereo: Chan := libvlc_AudioChannel_RStereo;
    acmLeft:          Chan := libvlc_AudioChannel_Left;
    acmRight:         Chan := libvlc_AudioChannel_Right;
    acmDolby:         Chan := libvlc_AudioChannel_Dolbys;
  else
    { acmMono: mixer downmix - leave VLC untouched }
    Chan := libvlc_AudioChannel_Stereo;
  end;

  if (FAudioChannelMode <> acmMono) then
    libvlc_audio_set_channel(P.GetPlayerHandle(), Chan);
end;

{ Bind the equalizer handle to a deck (or release it when
  Enabled = False). FEqHandle is created lazily. }
procedure TPasLibVlcCrossfadePlayer.ApplyEqualizerToDeck(ADeck: Integer);
var
  P: TPasLibVlcPlayer;
begin
  if MsgCheckInvalid(ADeck) then Exit;
  P := FDecks[ADeck].Player;
  if (P = NIL) or (P.GetPlayerHandle() = NIL) then Exit;

  if FEqualizerEnabled and (FEqHandle <> NIL) then
    libvlc_media_player_set_equalizer(P.GetPlayerHandle(), FEqHandle)
  else
    libvlc_media_player_set_equalizer(P.GetPlayerHandle(), NIL);
end;

{ Copy a deck's track/title/chapter list into AList.
  Format "Name" + Object=TrackId (cast to TObject), as usual with
  TPasLibVlcPlayer.GetAudioTrackList.
  AKind: 0 = audio tracks, 1 = subtitle tracks, 2 = titles,
  3 = chapters. }
procedure TPasLibVlcCrossfadePlayer.FetchTrackList(ADeck: Integer;
  AList: TStrings; AKind: Integer);
var
  P: TPasLibVlcPlayer;
  List: TStringList;
  I: Integer;
begin
  if (AList = NIL) then Exit;
  AList.Clear();
  if MsgCheckInvalid(ADeck) then Exit;
  P := FDecks[ADeck].Player;
  if (P = NIL) then Exit;

  List := NIL;
  try
    case AKind of
      0: List := P.GetAudioTrackList();
      1: List := P.GetVideoSubtitleList();
      2: List := P.GetVideoTitleList();
    end;
    if (List <> NIL) then
    begin
      for I := 0 to List.Count - 1 do
        AList.AddObject(List.Strings[I], List.Objects[I]);
    end;
  finally
    List.Free;
  end;
end;

{ ---------------------- Feature 1: TRUE zoom-to-point & panning ----------- }

{ ---------------------- TODO 1: container zoom engine -------------------- }
{ The mechanism: BOTH deck players sit in an inner container panel
  (FZoomPanel). Zooming means: enlarge and move the container panel via
  SetBounds. The outer FVideoParent clips the overhang automatically
  (Windows HWND clipping) - no renderer bugs, no stripes, zoomable
  exactly at the mouse pointer, smooth drag panning, and it works with
  EVERY video renderer (Direct3D, OpenGL, Direct2D, CPU). VLC scales
  the video itself into the (now larger) window - set_scale(0) stays
  auto-fit. }

{ Create the inner container panel (if needed) and dock it into
  FVideoParent. Both deck players are placed inside (alClient). }
procedure TPasLibVlcCrossfadePlayer.EnsureZoomPanel;
var
  I: Integer;
begin
  if (FVideoParent = NIL) then Exit;
  if (FZoomPanel = NIL) then
  begin
    FZoomPanel := TPanel.Create(Self);
    FZoomPanel.Name := 'XFadeZoomPanel';
    FZoomPanel.Parent := FVideoParent;
    FZoomPanel.Color := clBlack;
    FZoomPanel.BevelOuter := bvNone;
    FZoomPanel.Caption := '';
    FZoomPanel.Align := alClient;   { initial: full-cover }
    { Apply the layout after all Aligns are docked }
  end;
  if (FZoomPanel.Parent <> FVideoParent) then
    FZoomPanel.Parent := FVideoParent;

  { Both decks (including lazily created ones) into the container }
  for I := 0 to 1 do
  begin
    if (FDecks[I].Player <> NIL) and
       (FDecks[I].Player.Parent <> FZoomPanel) then
    begin
      FDecks[I].Player.Parent := FZoomPanel;
      FDecks[I].Player.Align := alClient;
      FDecks[I].Player.Visible := True;
    end;
  end;
end;

{ Apply the FZoomPanel layout from FZoomScale/FZoomOriginX/Y onto the
  parent: SetBounds(OriginX, OriginY, Round(W*Scale), Round(H*Scale)).
  For scale <= 1.0 exactly full-cover (offsets 0, full parent size, so
  the video remains completely visible). }
procedure TPasLibVlcCrossfadePlayer.ApplyZoomPanelLayout;
var
  W, H, NewW, NewH: Integer;
begin
  if (FVideoParent = NIL) or (FZoomPanel = NIL) then Exit;
  if (FZoomScale <= 1.0) then
  begin
    { not zoomed: fill the parent exactly }
    FZoomOriginX := 0;
    FZoomOriginY := 0;
    FZoomPanel.SetBounds(0, 0, FVideoParent.Width, FVideoParent.Height);
    Exit;
  end;

  W := FVideoParent.Width;
  H := FVideoParent.Height;
  NewW := Max(1, Round(W * FZoomScale));
  NewH := Max(1, Round(H * FZoomScale));

  { Clamp the offsets to the parent bounds: the zoomed section must not
    run completely out of the visible area. Allowed offsets are
    -(NewW - W) .. 0. }
  if (FZoomOriginX > 0) then FZoomOriginX := 0;
  if (FZoomOriginY > 0) then FZoomOriginY := 0;
  if (FZoomOriginX < W - NewW) then FZoomOriginX := W - NewW;
  if (FZoomOriginY < H - NewH) then FZoomOriginY := H - NewH;

  FZoomPanel.SetBounds(FZoomOriginX, FZoomOriginY, NewW, NewH);
end;

{ TODO 2b: VLC 3.x activates video-filter reliably when the filter list
  is present as an instance option '--video-filter=blur:sepia:...' at
  libvlc_new. TPasLibVlcPlayer takes StartOptions into account before
  instance creation. Here we maintain ONLY the filter entry - foreign
  entries of the user remain untouched. }
procedure TPasLibVlcCrossfadePlayer.SyncDeckFilterStartOptions(
  ADeck: Integer);
var
  P: TPasLibVlcPlayer;
  FilterList: string;
  I: Integer;
begin
  if MsgCheckInvalid(ADeck) then Exit;
  P := FDecks[ADeck].Player;
  if (P = NIL) then Exit;

  { Build the filter list as in BuildMediaOptions (including transform
    for rotation/mirror - without transform-type, which is a media
    option and stays there). }
  FilterList := '';
  if FFilterBlur then
    FilterList := AppendFilterName(FilterList, 'blur');
  if FFilterSharpen then
    FilterList := AppendFilterName(FilterList, 'sharpen');
  if FFilterSepia then
    FilterList := AppendFilterName(FilterList, 'sepia');
  if FFilterEdge then
    FilterList := AppendFilterName(FilterList, 'edge');
  if FFilterGradient then
    FilterList := AppendFilterName(FilterList, 'gradient');
  if FFilterNoise then
    FilterList := AppendFilterName(FilterList, 'noise');
  if FFilterPsychedelic then
    FilterList := AppendFilterName(FilterList, 'psychedelic');
  if FFilterPosterize then
    FilterList := AppendFilterName(FilterList, 'posterize');
  if FFilterPuzzle then
    FilterList := AppendFilterName(FilterList, 'puzzle');
  if FFilterWave then
    FilterList := AppendFilterName(FilterList, 'wave');
  if (FVideoRotation <> 0) or FMirrorHoriz or FMirrorVert then
    FilterList := AppendFilterName(FilterList, 'transform');

  { Remove old --video-filter entries, then set the new one (if filters
    are active). Duplicates would not be a problem on VLC's side, but
    clean is clean. }
  for I := P.StartOptions.Count - 1 downto 0 do
  begin
    if (Pos('--video-filter', P.StartOptions.Strings[I]) = 1) then
      P.StartOptions.Delete(I);
  end;
  if (FilterList <> '') then
    P.StartOptions.Add('--video-filter=' + FilterList);
end;

{ Returns the exact current filter string - identical to the FilterList
  built in SyncDeckFilterStartOptions (and thus also compatible with
  BuildMediaOptions). Stored as the key in TXFadeDeck.ActiveFilterKey
  so it can be detected whether the deck player must be recreated
  because of a filter change. }
function TPasLibVlcCrossfadePlayer.BuildFilterKey: string;
begin
  Result := '';
  if FFilterBlur then
    Result := AppendFilterName(Result, 'blur');
  if FFilterSharpen then
    Result := AppendFilterName(Result, 'sharpen');
  if FFilterSepia then
    Result := AppendFilterName(Result, 'sepia');
  if FFilterEdge then
    Result := AppendFilterName(Result, 'edge');
  if FFilterGradient then
    Result := AppendFilterName(Result, 'gradient');
  if FFilterNoise then
    Result := AppendFilterName(Result, 'noise');
  if FFilterPsychedelic then
    Result := AppendFilterName(Result, 'psychedelic');
  if FFilterPosterize then
    Result := AppendFilterName(Result, 'posterize');
  if FFilterPuzzle then
    Result := AppendFilterName(Result, 'puzzle');
  if FFilterWave then
    Result := AppendFilterName(Result, 'wave');
  if (FVideoRotation <> 0) or FMirrorHoriz or FMirrorVert then
    Result := AppendFilterName(Result, 'transform');
end;

{ TODO 2b fix (VLC 3.x): TPasLibVlcPlayer.GetVlcInstance() copies the
  StartOptions EXACTLY ONCE - at the first GetPlayerHandle()
  (libvlc_new). Later changes to StartOptions have no effect;
  :video-filter as a media option is ignored by VLC 3.x for most video
  filters. Therefore: if the filter key has changed since the last
  player creation, the deck player is rebuilt completely.
  Order (critical!):
    1. DetachDeckAudio  - unregister the callbacks BEFORE the player dies
    2. Player.Stop + FreeAndNil - release the old VLC instance
    3. GetDeck          - create a fresh player (docks into FZoomPanel)
    4. SyncDeckFilterStartOptions - write --video-filter into the
       StartOptions BEFORE any GetPlayerHandle()/libvlc_new runs
  Only afterwards may AttachDeckAudio (and thus GetPlayerHandle) come -
  the callers (PlayOnDeck/CrossfadeTo) do this in that order. }
procedure TPasLibVlcCrossfadePlayer.RecreateDeckIfFilterChanged(
  ADeck: Integer);
var
  NewKey: string;
begin
  if MsgCheckInvalid(ADeck) then Exit;
  if (csDesigning in ComponentState) then Exit;

  NewKey := BuildFilterKey;

  if (FDecks[ADeck].Player <> NIL)
    and (FDecks[ADeck].ActiveFilterKey <> NewKey) then
  begin
    { The old player carries a DIFFERENT filter list inside: remove it.
      Detach BEFORE Stop/Free, otherwise the audio callbacks fire into a
      freed user_data record. }
    DetachDeckAudio(ADeck);
    FDecks[ADeck].Player.Stop();
    FreeAndNil(FDecks[ADeck].Player);
  end;

  { Create a fresh player if needed - with FVideoParent set, GetDeck
    docks it into the FZoomPanel automatically (alClient). }
  GetDeck(ADeck);

  { Write the StartOptions NOW: the new player has no handle yet; the
    next GetPlayerHandle() (from AttachDeckAudio or Play) takes
    --video-filter into libvlc_new. }
  SyncDeckFilterStartOptions(ADeck);

  FDecks[ADeck].ActiveFilterKey := NewKey;
end;

{ TRUE zoom-to-point: the image point under the mouse stays exactly in
  place. Math in PARENT pixels (not video pixels - the window does the
  scaling, the video is pulled along via auto-fit):
  - RelX/RelY = relative mouse position in the visible parent area.
  - The new window is Scale times as large as the parent; it is shifted
    so the mouse point keeps the same relative position in the NEW
    window: NewOrigin = Mouse - Rel * NewSize. }
procedure TPasLibVlcCrossfadePlayer.ZoomAtPoint(ANewScale: Single;
  AMouseX, AMouseY: Integer);
var
  W, H, NewW, NewH: Integer;
  RelX, RelY: Double;
  NewOriginX, NewOriginY: Integer;
begin
  if (csDesigning in ComponentState) then Exit;
  if (FVideoParent = NIL) then Exit;
  W := FVideoParent.Width;
  H := FVideoParent.Height;
  if (W <= 0) or (H <= 0) then Exit;

  { Clamp the scale }
  if (ANewScale < 1.0) then ANewScale := 1.0;
  if (ANewScale > 10.0) then ANewScale := 10.0;

  EnsureZoomPanel;
  if (FZoomPanel = NIL) then Exit;

  { Relative mouse position in the parent (clamped to 0..1) }
  RelX := AMouseX / W;
  RelY := AMouseY / H;
  if (RelX < 0.0) then RelX := 0.0;
  if (RelX > 1.0) then RelX := 1.0;
  if (RelY < 0.0) then RelY := 0.0;
  if (RelY > 1.0) then RelY := 1.0;

  if (ANewScale <= 1.0) then
  begin
    ResetZoom;
    Exit;
  end;

  NewW := Max(1, Round(W * ANewScale));
  NewH := Max(1, Round(H * ANewScale));

  { Anchor: the point under the mouse keeps its relative position in the
    window - shift the origin so it lands at the same spot. Any existing
    zoom is carried along (continuous zooming: we start from the
    unzoomed parent and factor in the current window position). }
  if (FZoomScale > 1.0) then
  begin
    { already zoomed: compute the point's current relative position in
      the zoomed window, then set it anew }
    RelX := (AMouseX - FZoomOriginX) / (W * FZoomScale);
    RelY := (AMouseY - FZoomOriginY) / (H * FZoomScale);
    if (RelX < 0.0) then RelX := 0.0;
    if (RelX > 1.0) then RelX := 1.0;
    if (RelY < 0.0) then RelY := 0.0;
    if (RelY > 1.0) then RelY := 1.0;
  end;

  NewOriginX := Round(AMouseX - RelX * NewW);
  NewOriginY := Round(AMouseY - RelY * NewH);

  { Clamp to the parent bounds (see ApplyZoomPanelLayout) }
  if (NewOriginX > 0) then NewOriginX := 0;
  if (NewOriginY > 0) then NewOriginY := 0;
  if (NewOriginX < W - NewW) then NewOriginX := W - NewW;
  if (NewOriginY < H - NewH) then NewOriginY := H - NewH;

  FZoomScale := ANewScale;
  FZoomOriginX := NewOriginX;
  FZoomOriginY := NewOriginY;
  FZoomRect := Rect(-NewOriginX, -NewOriginY,
    -NewOriginX + NewW, -NewOriginY + NewH);
  ApplyZoomPanelLayout;
end;

{ Drag panning in PARENT pixels: shift the window offset directly by
  the screen deltas (the scaling is in the window, not in the deltas -
  hence NO pre-factor). }
procedure TPasLibVlcCrossfadePlayer.PanZoom(ADeltaX, ADeltaY: Integer);
var
  W, H, NewW, NewH: Integer;
begin
  if (csDesigning in ComponentState) then Exit;
  if (FVideoParent = NIL) or (FZoomPanel = NIL) then Exit;
  if (FZoomScale <= 1.0) then Exit;   { nothing to pan without zoom }

  W := FVideoParent.Width;
  H := FVideoParent.Height;
  NewW := Max(1, Round(W * FZoomScale));
  NewH := Max(1, Round(H * FZoomScale));

  { Drag the window along: mouse to the right -> the image section
    follows to the right -> the window offset decreases }
  FZoomOriginX := FZoomOriginX - ADeltaX;
  FZoomOriginY := FZoomOriginY - ADeltaY;

  { Clamp the bounds }
  if (FZoomOriginX > 0) then FZoomOriginX := 0;
  if (FZoomOriginY > 0) then FZoomOriginY := 0;
  if (FZoomOriginX < W - NewW) then FZoomOriginX := W - NewW;
  if (FZoomOriginY < H - NewH) then FZoomOriginY := H - NewH;

  FZoomRect := Rect(-FZoomOriginX, -FZoomOriginY,
    -FZoomOriginX + NewW, -FZoomOriginY + NewH);
  FZoomPanel.SetBounds(FZoomOriginX, FZoomOriginY, NewW, NewH);
end;

{ Reset the zoom: container full-cover, offsets 0. }
procedure TPasLibVlcCrossfadePlayer.ResetZoom;
begin
  if (csDesigning in ComponentState) then Exit;
  FZoomScale := 1.0;
  FZoomRect := Rect(0, 0, 0, 0);
  FZoomOriginX := 0;
  FZoomOriginY := 0;
  if (FZoomPanel <> NIL) and (FVideoParent <> NIL) then
    FZoomPanel.SetBounds(0, 0, FVideoParent.Width, FVideoParent.Height);
end;

{ ---------------------- TODO 2a: live picture controls ------------------- }
{ Take effect IMMEDIATELY without reload: libvlc_video_set_adjust_int/
  float sets the values in the running video output. Ranges (libVLC
  docs): contrast 0.0..2.0, brightness 0.0..2.0, hue 0..360, saturation
  0.0..3.0, gamma 0.01..10.0. libVLC clamps values outside by itself. }

procedure TPasLibVlcCrossfadePlayer.ApplyVideoAdjustToDeck(ADeck: Integer);
var
  P: TPasLibVlcPlayer;
  H: libvlc_media_player_t_ptr;
begin
  if MsgCheckInvalid(ADeck) then Exit;
  P := FDecks[ADeck].Player;
  if (P = NIL) then Exit;
  H := P.GetPlayerHandle();
  if (H = NIL) then Exit;

  if FAdjustEnabled then
  begin
    libvlc_video_set_adjust_int(H, libvlc_adjust_Enable, 1);
    libvlc_video_set_adjust_float(H, libvlc_adjust_Contrast, FContrast);
    libvlc_video_set_adjust_float(H, libvlc_adjust_Brightness,
      FBrightness);
    libvlc_video_set_adjust_int(H, libvlc_adjust_Hue, FHue);
    libvlc_video_set_adjust_float(H, libvlc_adjust_Saturation,
      FSaturation);
    libvlc_video_set_adjust_float(H, libvlc_adjust_Gamma, FGamma);
  end
  else
  begin
    { adjust off: reset to neutral once and switch it off }
    libvlc_video_set_adjust_float(H, libvlc_adjust_Contrast, 1.0);
    libvlc_video_set_adjust_float(H, libvlc_adjust_Brightness, 1.0);
    libvlc_video_set_adjust_int(H, libvlc_adjust_Hue, 0);
    libvlc_video_set_adjust_float(H, libvlc_adjust_Saturation, 1.0);
    libvlc_video_set_adjust_float(H, libvlc_adjust_Gamma, 1.0);
    libvlc_video_set_adjust_int(H, libvlc_adjust_Enable, 0);
  end;
end;

procedure TPasLibVlcCrossfadePlayer.SetVideoAdjustEnabled(
  const Value: Boolean);
var
  I: Integer;
begin
  if (FAdjustEnabled = Value) then Exit;
  FAdjustEnabled := Value;
  if not (csDesigning in ComponentState) then
    for I := 0 to 1 do
      if (FDecks[I].Player <> NIL) then
        ApplyVideoAdjustToDeck(I);
end;

procedure TPasLibVlcCrossfadePlayer.SetVideoContrast(const Value: Single);
begin
  FContrast := Value;
  if FAdjustEnabled and not (csDesigning in ComponentState) then
    ApplyVideoAdjustToDeck(FActiveDeck);
end;

procedure TPasLibVlcCrossfadePlayer.SetVideoBrightness(const Value: Single);
begin
  FBrightness := Value;
  if FAdjustEnabled and not (csDesigning in ComponentState) then
    ApplyVideoAdjustToDeck(FActiveDeck);
end;

procedure TPasLibVlcCrossfadePlayer.SetVideoHue(const Value: Integer);
begin
  FHue := Value;
  if FAdjustEnabled and not (csDesigning in ComponentState) then
    ApplyVideoAdjustToDeck(FActiveDeck);
end;

procedure TPasLibVlcCrossfadePlayer.SetVideoSaturation(
  const Value: Single);
begin
  FSaturation := Value;
  if FAdjustEnabled and not (csDesigning in ComponentState) then
    ApplyVideoAdjustToDeck(FActiveDeck);
end;

procedure TPasLibVlcCrossfadePlayer.SetVideoGamma(const Value: Single);
begin
  FGamma := Value;
  if FAdjustEnabled and not (csDesigning in ComponentState) then
    ApplyVideoAdjustToDeck(FActiveDeck);
end;

{ ---------------------- Feature 2: audio channels & EQ -------------------- }

{ Switch AudioChannelMode live on BOTH decks. acmMono is NOT passed to
  VLC - the DirectSound mixer mixes (L+R) div 2 onto both channels (see
  RefillStreamBuffer). }
procedure TPasLibVlcCrossfadePlayer.SetAudioChannelMode(
  const Value: TVlcAudioChannelMode);
begin
  if (FAudioChannelMode = Value) then Exit;
  FAudioChannelMode := Value;
  { Only mono is mixer-side - all other modes immediately to both decks }
  if (FAudioChannelMode <> acmMono) then
  begin
    ApplyAudioChannelToDeck(0);
    ApplyAudioChannelToDeck(1);
  end
  else
  begin
    { mono: reset the VLC channel mode to Stereo so the downmix in the
      mixer works on true stereo material }
    FAudioChannelMode := acmStereo;
    ApplyAudioChannelToDeck(0);
    ApplyAudioChannelToDeck(1);
    FAudioChannelMode := acmMono;   { restore the mixer flag }
  end;
end;

{ Equalizer on/off: create the handle lazily and apply it to both decks. }
procedure TPasLibVlcCrossfadePlayer.SetEqualizerEnabled(
  const Value: Boolean);
begin
  if (FEqualizerEnabled = Value) then Exit;
  FEqualizerEnabled := Value;

  if FEqualizerEnabled and (FEqHandle = NIL) then
    FEqHandle := libvlc_audio_equalizer_new();

  { Apply to BOTH decks (the inactive deck picks it up at the next play
    anyway, the active one immediately) }
  ApplyEqualizerToDeck(0);
  ApplyEqualizerToDeck(1);
end;

procedure TPasLibVlcCrossfadePlayer.SetEqualizerPreamp(
  const Value: Single);
var
  V: Single;
begin
  V := Value;
  if (V < -20.0) then V := -20.0;
  if (V > 20.0) then V := 20.0;
  if (FEqualizerPreamp = V) then Exit;
  FEqualizerPreamp := V;

  if (FEqHandle = NIL) then
    FEqHandle := libvlc_audio_equalizer_new();
  if (FEqHandle <> NIL) then
  begin
    libvlc_audio_equalizer_set_preamp(FEqHandle, V);
    if FEqualizerEnabled then
    begin
      ApplyEqualizerToDeck(0);
      ApplyEqualizerToDeck(1);
    end;
  end;
end;

{ Set the band gain (10 bands: index 0..9) - apply live to both decks. }
procedure TPasLibVlcCrossfadePlayer.SetEqualizerBand(ABandIndex: Integer;
  ADbValue: Single);
begin
  if (ABandIndex < 0) or (ABandIndex > 9) then Exit;

  if (FEqHandle = NIL) then
    FEqHandle := libvlc_audio_equalizer_new();
  if (FEqHandle = NIL) then Exit;

  if (ADbValue < -20.0) then ADbValue := -20.0;
  if (ADbValue > 20.0) then ADbValue := 20.0;

  libvlc_audio_equalizer_set_amp_at_index(FEqHandle, ADbValue,
    unsigned_t(ABandIndex));

  { Apply immediately when active (or just activated) }
  if FEqualizerEnabled then
  begin
    ApplyEqualizerToDeck(0);
    ApplyEqualizerToDeck(1);
  end;
end;

function TPasLibVlcCrossfadePlayer.GetEqualizerBand(
  ABandIndex: Integer): Single;
begin
  Result := 0.0;
  if (ABandIndex < 0) or (ABandIndex > 9) then Exit;
  if (FEqHandle = NIL) then Exit;
  Result := libvlc_audio_equalizer_get_amp_at_index(FEqHandle,
    unsigned_t(ABandIndex));
end;

{ Classic 19 DSP presets of VLC (index 0..18) - order as in the preset
  table hard-wired in VLC's equalizer.cpp. }
procedure TPasLibVlcCrossfadePlayer.GetEqualizerPresetNames(AList: TStrings);
const
  PRESET_NAMES: array[0..18] of string = (
    '(Default)',
    'Classical',
    'Club',
    'Dance',
    'Full Bass',
    'Full Bass & Treble',
    'Full Treble',
    'Laptop',
    'Large Hall',
    'Live',
    'Loudness',
    'Party',
    'Pop',
    'Reggae',
    'Rock',
    'Ska',
    'Soft',
    'Soft Rock',
    'Techno');
var
  I: Integer;
begin
  if (AList = NIL) then Exit;
  AList.Clear();
  for I := Low(PRESET_NAMES) to High(PRESET_NAMES) do
    AList.AddObject(PRESET_NAMES[I], TObject(I));
end;

{ Load a preset: takes the band values from VLC's internal preset table
  (libvlc_audio_equalizer_new_from_preset) and replaces our EQ handle -
  the preamp is carried over, the equalizer stays on if it was on (or
  is switched on). }
procedure TPasLibVlcCrossfadePlayer.ApplyEqualizerPreset(APresetIndex: Integer);
var
  NewEq: libvlc_equalizer_t_ptr;
begin
  if (APresetIndex < 0) then Exit;
  { Check the preset count dynamically (VLC 3 reports 18 presets,
    index 0..18 including "(Default)") }
  if Assigned(libvlc_audio_equalizer_get_preset_count) then
  begin
    if (DWORD(APresetIndex) >=
      DWORD(libvlc_audio_equalizer_get_preset_count())) then Exit;
  end
  else if (APresetIndex > 18) then
    Exit;

  NewEq := libvlc_audio_equalizer_new_from_preset(
    unsigned_t(APresetIndex));
  if (NewEq = NIL) then Exit;

  { Release the old handle, adopt the new one }
  if (FEqHandle <> NIL) then
    libvlc_audio_equalizer_release(FEqHandle);
  FEqHandle := NewEq;

  { Adopt the preamp from the preset (VLC sets it at new_from_preset) }
  if (FEqHandle <> NIL) then
    FEqualizerPreamp := libvlc_audio_equalizer_get_preamp(FEqHandle);

  { Apply to both decks - also silently enables the EQ so a preset call
    does not secretly do nothing }
  if not FEqualizerEnabled then
  begin
    FEqualizerEnabled := True;
  end;
  ApplyEqualizerToDeck(0);
  ApplyEqualizerToDeck(1);
end;

{ ---------------------- Feature 3: video filters -------------------------- }

{ Validate the rotation (only 0/90/180/270 allowed) and arm the filter
  options - filters are :video-filter options, so they only take effect
  at the next load (ReloadCurrentWithFilters) or immediately via the
  adjust API (black & white). }
procedure TPasLibVlcCrossfadePlayer.SetVideoRotation(const Value: Integer);
var
  V: Integer;
begin
  V := Value;
  if (V <> 0) and (V <> 90) and (V <> 180) and (V <> 270) then
    V := 0;
  if (FVideoRotation = V) then Exit;
  FVideoRotation := V;
end;

{ Black & white can be switched LIVE: enable the adjust filter and pull
  the saturation to 0 (color off) or back to 1.0. }
procedure TPasLibVlcCrossfadePlayer.SetFilterBlackAndWhite(
  const Value: Boolean);
begin
  if (FFilterBlackAndWhite = Value) then Exit;
  FFilterBlackAndWhite := Value;
  { Apply immediately to the active deck - no reload needed }
  ApplyBlackAndWhiteLive;
end;

{ Set the deinterlace mode: LIVE via libvlc_video_set_deinterlace (as
  the player unit does in UpdateDeInterlace) on the active deck; at the
  same time the mode lands in the media options at the next load.
  Empty string = deinterlace off. }
procedure TPasLibVlcCrossfadePlayer.SetDeinterlaceModeProp(
  const Value: string);
var
  P: TPasLibVlcPlayer;
  H: libvlc_media_player_t_ptr;
  V: string;
begin
  V := Trim(Value);
  if (V = FDeinterlaceMode) then Exit;
  FDeinterlaceMode := V;

  P := GetActivePlayer;
  if (P = NIL) then Exit;
  H := P.GetPlayerHandle();
  if (H = NIL) then Exit;

  if (FDeinterlaceMode <> '') then
    libvlc_video_set_deinterlace(H,
      PAnsiChar(AnsiString(FDeinterlaceMode)))
  else
    libvlc_video_set_deinterlace(H, NIL);
end;

{ Black & white is switchable live via adjust saturation (sets
  saturation 0 - a classic DSP trick, no video-filter reload needed).
  All other effect switches are reload options; to give immediate
  feedback here as well, we switch B/W live. }
procedure TPasLibVlcCrossfadePlayer.ApplyBlackAndWhiteLive;
var
  P: TPasLibVlcPlayer;
  SatValue: Single;
begin
  P := GetActivePlayer;
  if (P = NIL) or (P.GetPlayerHandle() = NIL) then Exit;

  if FFilterBlackAndWhite then
    SatValue := 0.0
  else
    SatValue := 1.0;

  { Enable the adjust filter, then set the saturation }
  libvlc_video_set_adjust_int(P.GetPlayerHandle(),
    libvlc_adjust_Enable, 1);
  libvlc_video_set_adjust_float(P.GetPlayerHandle(),
    libvlc_adjust_Saturation, SatValue);
end;

{ Reloads the active deck's current medium on the INACTIVE deck with the
  current filter options and makes a quick 150 ms crossfade over to it.
  VLC 3.x fix: the target deck player is REBUILT WITHOUT EXCEPTION
  (Detach -> Stop -> FreeAndNil), because libvlc_new only accepts
  StartOptions (--video-filter=...) at the VERY FIRST GetPlayerHandle -
  reusing the old player would ignore the new filter selection. The
  fresh player is equipped with SyncDeckFilterStartOptions beforehand,
  BEFORE any GetPlayerHandle() (AttachDeckAudio/Play) runs. }
procedure TPasLibVlcCrossfadePlayer.ReloadCurrentWithFilters;
var
  A, B: Integer;
  CurMrl: WideString;
  CurPos: Int64;
  SavedCrossfadeMs: DWORD;
  OptList: TStringList;
  Options: array of WideString;
  I, OptCount: Integer;
  NewPlayer: TPasLibVlcPlayer;
begin
  if (csDesigning in ComponentState) then Exit;
  EnsureRuntime;

  A := FActiveDeck;
  B := 1 - A;
  CurMrl := FDecks[A].LastMrl;
  if (CurMrl = '') then Exit;      { nothing playing - nothing to load }
  CurPos := GetMediaTime(A);

  { Recreate the target deck player unconditionally NEW: only this way
    the fresh VLC instance gets --video-filter at libvlc_new. Detach
    BEFORE Stop/Free so the audio callbacks do not fire into a freed
    user_data record. }
  DetachDeckAudio(B);
  if (FDecks[B].Player <> NIL) then
  begin
    FDecks[B].Player.Stop();
    FreeAndNil(FDecks[B].Player);
  end;

  { Create a fresh player (docks into the FZoomPanel when FVideoParent is
    set), THEN write the filter StartOptions - still before the first
    GetPlayerHandle() - and remember the key. }
  GetDeck(B);
  SyncDeckFilterStartOptions(B);
  FDecks[B].ActiveFilterKey := BuildFilterKey;

  { Drain the ring; only now register the audio callbacks
    (AttachDeckAudio calls GetPlayerHandle -> libvlc_new with the fresh
    --video-filter StartOptions) }
  RingReset(FDecks[B].Ring);
  AttachDeckAudio(B);
  FDecks[B].PausedByVLC := False;

  { Collect the options and pass them as an open WideString array }
  OptList := TStringList.Create;
  try
    BuildMediaOptions(OptList);
    OptCount := OptList.Count;
    SetLength(Options, OptCount);
    for I := 0 to OptCount - 1 do
      Options[I] := OptList.Strings[I];
  finally
    OptList.Free;
  end;

  { Quick crossfade (150 ms) to the freshly loaded medium }
  SavedCrossfadeMs := FCrossfadeTimeMs;
  FCrossfadeTimeMs := 150;

  FFadeLen := (XFADE_SAMPLE_RATE * FCrossfadeTimeMs) div 1000;
  if FFadeLen = 0 then FFadeLen := 1;
  FFadePos := 0;
  FPhase := xfpCrossfade;
  FPausedSilent := False;
  FXFadeStartPending := True;
  FPendingDeck := B;

  try
    { Start the new medium on the target deck (with options) }
    NewPlayer := GetDeck(B);
    if (OptCount > 0) then
      NewPlayer.Play(CurMrl, Options)
    else
      NewPlayer.Play(CurMrl);
    FDecks[B].LastMrl := CurMrl;

    { Continue playing at the old position - only once the player runs;
      VLC accepts the position before the play has ended only
      unreliably, therefore set it directly here (after Play) }
    if (CurPos > 0) then
      NewPlayer.SetVideoPosInMs(CurPos);

    { Catch the live controls up on the fresh target deck: audio channel,
      equalizer and picture controls (adjust) are per player handle and
      are lost after the recreation. }
    ApplyAudioChannelToDeck(B);
    if FEqualizerEnabled then
      ApplyEqualizerToDeck(B);
    if FAdjustEnabled then
      ApplyVideoAdjustToDeck(B);
    if (FZoomScale > 1.0) then
      ApplyZoomPanelLayout;
  finally
    { Restore the crossfade duration }
    FCrossfadeTimeMs := SavedCrossfadeMs;
  end;

  { Without audio crossfade (or without a video swap mode) there is no
    HandleCrossfadeDone swap: then bring the freshly filtered deck to
    the front IMMEDIATELY, otherwise the unfiltered layer stays visible. }
  if (not FAudioCrossfadeEnabled) or (FDeckSwapMode = vsmNone) then
    ShowVideoDeck(B);
end;

{ ---------------------- Feature 4: logo & marquee ------------------------ }

{ Switch the logo overlay (PNG with alpha) on the ACTIVE deck on/off
  via libvlc_video_set_logo_int/string: Enable, File, X, Y, Opacity. }
procedure TPasLibVlcCrossfadePlayer.SetLogoOverlay(AEnabled: Boolean;
  const AFileName: string; AX, AY, AOpacity: Integer);
var
  P: TPasLibVlcPlayer;
  H: libvlc_media_player_t_ptr;
begin
  if (csDesigning in ComponentState) then Exit;
  P := GetActivePlayer;
  if (P = NIL) then Exit;
  H := P.GetPlayerHandle();
  if (H = NIL) then Exit;

  if AEnabled and (AFileName <> '') then
  begin
    libvlc_video_set_logo_string(H, libvlc_logo_File,
      PAnsiChar(AnsiString(AFileName)));
    libvlc_video_set_logo_int(H, libvlc_logo_X, AX);
    libvlc_video_set_logo_int(H, libvlc_logo_Y, AY);
    { Opacity 0..255 }
    if (AOpacity < 0) then AOpacity := 0;
    if (AOpacity > 255) then AOpacity := 255;
    libvlc_video_set_logo_int(H, libvlc_logo_Opacity, AOpacity);
    libvlc_video_set_logo_int(H, libvlc_logo_Enable, 1);
  end
  else
  begin
    { Hide the logo }
    libvlc_video_set_logo_int(H, libvlc_logo_Enable, 0);
  end;
end;

{ Marquee text overlay on the ACTIVE deck: position, font size,
  opacity (0..255) and color (RGB, e.g. 0x00FFFFFF for white). }
procedure TPasLibVlcCrossfadePlayer.SetMarqueeOverlay(AEnabled: Boolean;
  const AText: string; AX, AY, AFontSize, AOpacity, AColor: Integer);
var
  P: TPasLibVlcPlayer;
  H: libvlc_media_player_t_ptr;
begin
  if (csDesigning in ComponentState) then Exit;
  P := GetActivePlayer;
  if (P = NIL) then Exit;
  H := P.GetPlayerHandle();
  if (H = NIL) then Exit;

  if AEnabled and (AText <> '') then
  begin
    libvlc_video_set_marquee_string(H, libvlc_marquee_Text,
      PAnsiChar(AnsiString(AText)));
    libvlc_video_set_marquee_int(H, libvlc_marquee_X, AX);
    libvlc_video_set_marquee_int(H, libvlc_marquee_Y, AY);
    if (AFontSize > 0) then
      libvlc_video_set_marquee_int(H, libvlc_marquee_Size, AFontSize);
    if (AOpacity < 0) then AOpacity := 0;
    if (AOpacity > 255) then AOpacity := 255;
    libvlc_video_set_marquee_int(H, libvlc_marquee_Opacity, AOpacity);
    libvlc_video_set_marquee_int(H, libvlc_marquee_Color, AColor);
    libvlc_video_set_marquee_int(H, libvlc_marquee_Enable, 1);
  end
  else
  begin
    { Hide the marquee }
    libvlc_video_set_marquee_int(H, libvlc_marquee_Enable, 0);
  end;
end;

{ ---------------------- Feature 5: DVD/BD navigation --------------------- }

{ Pass mouse/keyboard input through to VLC (menu clicks in DVD/BD
  menus). Activated automatically at the first NavigateMenu call.
  AAction: 0 = Activate (OK), 1 = Up, 2 = Down, 3 = Left,
  4 = Right, 5 = Popup (VLC 3) - values as in libvlc_navigate_mode_t.
  The cast to libvlc_navigate_mode_t is compatible with D7 (subrange)
  and XE+ (enum) - both are ordinal. }
procedure TPasLibVlcCrossfadePlayer.NavigateMenu(AAction: Cardinal);
var
  P: TPasLibVlcPlayer;
  H: libvlc_media_player_t_ptr;
begin
  if (csDesigning in ComponentState) then Exit;
  P := GetActivePlayer;
  if (P = NIL) then Exit;
  H := P.GetPlayerHandle();
  if (H = NIL) then Exit;

  { Make sure input forwarding is on (idempotent) }
  if Assigned(libvlc_video_set_mouse_input) then
    libvlc_video_set_mouse_input(H, 1);
  if Assigned(libvlc_video_set_key_input) then
    libvlc_video_set_key_input(H, 1);

  if (AAction > 5) then AAction := 0;
  libvlc_media_player_navigate(H, libvlc_navigate_mode_t(AAction));
end;

{ Title list of the active deck: "Name" + Objects[i] = title id }
procedure TPasLibVlcCrossfadePlayer.GetTitles(AList: TStrings);
begin
  FetchTrackList(FActiveDeck, AList, 2);
end;

procedure TPasLibVlcCrossfadePlayer.SetTitle(AIndex: Integer);
var
  P: TPasLibVlcPlayer;
begin
  if (csDesigning in ComponentState) then Exit;
  P := GetActivePlayer;
  if (P = NIL) then Exit;
  P.SetVideoTitleById(AIndex);
end;

{ Chapter list of the ACTIVE title - VLC 3 provides it via
  libvlc_media_player_get_full_chapter_descriptions; the classic
  chapter API (get_chapter_count/set_chapter) covers 99% of the
  DVD cases. We stick to the simple wrappers. }
procedure TPasLibVlcCrossfadePlayer.GetChapters(AList: TStrings);
var
  P: TPasLibVlcPlayer;
  I, Count, Cur: Integer;
begin
  if (AList = NIL) then Exit;
  AList.Clear();
  P := GetActivePlayer;
  if (P = NIL) then Exit;

  Count := P.GetVideoChapterCount();
  if (Count <= 0) then Exit;

  Cur := P.GetVideoChapter();
  for I := 0 to Count - 1 do
  begin
    if (I = Cur) then
      AList.AddObject(Format('Chapter %d (active)', [I + 1]),
        TObject(I))
    else
      AList.AddObject(Format('Chapter %d', [I + 1]), TObject(I));
  end;
end;

procedure TPasLibVlcCrossfadePlayer.SetChapter(AIndex: Integer);
var
  P: TPasLibVlcPlayer;
begin
  if (csDesigning in ComponentState) then Exit;
  P := GetActivePlayer;
  if (P = NIL) then Exit;
  P.SetVideoChapter(AIndex);
end;

{ Audio track list of the active deck: "Name" + Objects[i] = track id }
procedure TPasLibVlcCrossfadePlayer.GetAudioTracks(AList: TStrings);
begin
  FetchTrackList(FActiveDeck, AList, 0);
end;

procedure TPasLibVlcCrossfadePlayer.SetAudioTrack(ATrackId: Integer);
var
  P: TPasLibVlcPlayer;
begin
  if (csDesigning in ComponentState) then Exit;
  P := GetActivePlayer;
  if (P = NIL) then Exit;
  P.SetAudioTrackById(ATrackId);
end;

{ Subtitle track list of the active deck }
procedure TPasLibVlcCrossfadePlayer.GetSubtitleTracks(AList: TStrings);
begin
  FetchTrackList(FActiveDeck, AList, 1);
end;

procedure TPasLibVlcCrossfadePlayer.SetSubtitleTrack(ATrackId: Integer);
var
  P: TPasLibVlcPlayer;
begin
  if (csDesigning in ComponentState) then Exit;
  P := GetActivePlayer;
  if (P = NIL) then Exit;
  P.SetVideoSubtitleById(ATrackId);
end;

{ Load a subtitle file (e.g. .srt/.sub/.idx) }
procedure TPasLibVlcCrossfadePlayer.LoadSubtitleFile(
  const AFileName: string);
var
  P: TPasLibVlcPlayer;
begin
  if (csDesigning in ComponentState) then Exit;
  if (AFileName = '') then Exit;
  P := GetActivePlayer;
  if (P = NIL) then Exit;
  P.SetVideoSubtitleFile(AFileName);
end;

{ Audio delay (in ms, positive = later). VLC takes microseconds - here
  ms -> us. }
procedure TPasLibVlcCrossfadePlayer.SetAudioDelayMsProperty(
  const Value: Integer);
var
  P: TPasLibVlcPlayer;
begin
  if (FAudioDelayMs = Value) then Exit;
  FAudioDelayMs := Value;
  P := GetActivePlayer;
  if (P = NIL) then Exit;
  P.SetAudioDelay(Int64(Value) * 1000);
end;

{ Subtitle delay (in ms, positive = later) }
procedure TPasLibVlcCrossfadePlayer.SetSubtitleDelayMsProperty(
  const Value: Integer);
var
  P: TPasLibVlcPlayer;
  H: libvlc_media_player_t_ptr;
begin
  if (FSubtitleDelayMs = Value) then Exit;
  FSubtitleDelayMs := Value;
  P := GetActivePlayer;
  if (P = NIL) then Exit;
  H := P.GetPlayerHandle();
  if (H = NIL) then Exit;
  libvlc_video_set_spu_delay(H, Int64(Value) * 1000);
end;

{ ======================================================================== }
{ PRO: shared-memory frame bridge (part A)                                }
{ ======================================================================== }

{ Changing the bridge name is only possible while closed -
  otherwise the SHM would have to be rebuilt under the new name. }
procedure TPasLibVlcCrossfadePlayer.SetFrameBridgeName(const Value: string);
begin
  if (FFrameBridgeName = Value) then Exit;
  if FFrameBridgeEnabled then
  begin
    { active: close first, rebind the name, reopen }
    BridgeClose;
    FFrameBridgeName := Value;
    BridgeOpen;
  end
  else
    FFrameBridgeName := Value;
end;

{ Switch the bridge on/off: opens or closes the shared-memory block.
  The decks' video callbacks are activated in PlayOnDeck/CrossfadeTo
  when the bridge is on (set_format RV32 + set_callbacks). }
procedure TPasLibVlcCrossfadePlayer.SetFrameBridgeEnabled(
  const Value: Boolean);
begin
  if (FFrameBridgeEnabled = Value) then Exit;
  FFrameBridgeEnabled := Value;

  if FFrameBridgeEnabled then
    BridgeOpen
  else
    BridgeClose;

  { If a medium is already running, switch the bridge mode live: on
    activation the next reload suffices (a filter reload without a
    filter change) - we restart the current medium once so VLC switches
    to callback rendering. }
  if not (csDesigning in ComponentState) then
  begin
    if FFrameBridgeEnabled and (FDecks[FActiveDeck].LastMrl <> '') then
    begin
      { Bridge mode needs the video callbacks on the player - they are
        set in PlayOnDeck. A short crossfade reload activates them
        reliably (150 ms, the position is preserved). }
      ReloadCurrentWithFilters;
    end;
  end;
end;

{ Open the SHM: CreateFileMapping(INVALID_HANDLE_VALUE = memory-backed)
  + MapViewOfFile. Size: header + RGBA32 frame of the desired format.
  As the frame size we take the active deck's; if nothing is known yet
  (nothing playing), we create a 1-frame block for VGA (640x480) and
  enlarge at the first real frame. }
procedure TPasLibVlcCrossfadePlayer.BridgeOpen;
var
  VW, VH: Integer;
  MaxSize: DWORD;
  AnsiName: AnsiString;
begin
  if (FShmBase <> NIL) then Exit;   { already open }

  if not GetDeckVideoSize(FActiveDeck, VW, VH) then
  begin
    VW := 640;
    VH := 480;
  end;
  { Round the pitch to 32-byte boundaries (VLC recommendation for
    callback buffers) }
  VW := (VW + 31) and (not 31);
  VH := (VH + 31) and (not 31);
  if (VW < 64) then VW := 64;
  if (VH < 64) then VH := 64;

  FShmMaxFrames := 1;   { one frame; the frame buffer follows the header }
  MaxSize := DWORD(SizeOf(TFrameBridgeHeader)) +
    DWORD(VW) * DWORD(VH) * 4;

  AnsiName := AnsiString(FFrameBridgeName);
  FShmMapHandle := CreateFileMapping(INVALID_HANDLE_VALUE, nil,
    PAGE_READWRITE, 0, MaxSize, PChar(AnsiName));
  if (FShmMapHandle = 0) then Exit;

  FShmBase := MapViewOfFile(FShmMapHandle, FILE_MAP_ALL_ACCESS, 0, 0, 0);
  if (FShmBase = NIL) then
  begin
    CloseHandle(FShmMapHandle);
    FShmMapHandle := 0;
    Exit;
  end;
  FShmViewSize := MaxSize;

  { Initialize the header }
  with PFrameBridgeHeader(FShmBase)^ do
  begin
    Magic := $564C4346;                 { 'VLCF' }
    FrameCounter := 0;
    Width := VW;
    Height := VH;
    Stride := VW * 4;
    AudioPeakL := 0.0;
    AudioPeakR := 0.0;
  end;
end;

{ Close the SHM: UnmapViewOfFile first, then CloseHandle - cleanly in
  that order, as the Win32 semantics prescribe. }
procedure TPasLibVlcCrossfadePlayer.BridgeClose;
begin
  if (FShmBase <> NIL) then
  begin
    { Mark the header as "no more frames" }
    if (FShmMapHandle <> 0) then
      PFrameBridgeHeader(FShmBase)^.FrameCounter := 0;
    UnmapViewOfFile(FShmBase);
    FShmBase := NIL;
  end;
  if (FShmMapHandle <> 0) then
  begin
    CloseHandle(FShmMapHandle);
    FShmMapHandle := 0;
  end;
  FShmViewSize := 0;
  FBridgeDeck := -1;
end;

{ Write a frame into the SHM. Called from the VLC video callback thread
  (display): copies the RGBA32 lines with explicit pitch (source and
  target may have different strides), updates the header and increments
  FrameCounter ATOMICALLY (InterlockedIncrement) so readers cleanly
  detect a frame change. Afterwards fires OnVideoFrame with the SHM
  buffer. }
procedure TPasLibVlcCrossfadePlayer.BridgeWriteFrame(AFrameBuffer: PByte;
  AWidth, AHeight, APitch: Integer);
var
  Hdr: PFrameBridgeHeader;
  Dest: PByte;
  Src: PByte;
  Y: Integer;
  Needed: DWORD;
begin
  if (FShmBase = NIL) or (AFrameBuffer = NIL) then Exit;
  if (AWidth <= 0) or (AHeight <= 0) then Exit;

  { Does the frame still fit into the mapped block? (The format may have
    changed since BridgeOpen - then map larger, as long as the name
    stays identical.) }
  Needed := DWORD(SizeOf(TFrameBridgeHeader)) +
    DWORD(AWidth) * DWORD(AHeight) * 4;
  if (Needed > FShmViewSize) then
  begin
    { Block too small: reopen with the current size }
    BridgeClose;
    FShmMaxFrames := 1;
    FShmMapHandle := CreateFileMapping(INVALID_HANDLE_VALUE, nil,
      PAGE_READWRITE, 0, Needed, PChar(AnsiString(FFrameBridgeName)));
    if (FShmMapHandle = 0) then Exit;
    FShmBase := MapViewOfFile(FShmMapHandle, FILE_MAP_ALL_ACCESS, 0, 0, 0);
    if (FShmBase = NIL) then
    begin
      CloseHandle(FShmMapHandle);
      FShmMapHandle := 0;
      Exit;
    end;
    FShmViewSize := Needed;
  end;

  Hdr := PFrameBridgeHeader(FShmBase);
  Dest := PByte(DWORD_PTR(FShmBase) + SizeOf(TFrameBridgeHeader));
  { Copy line by line: source with its pitch (APitch), target with
    stride = Width*4 (NOTE: tightly packed, no padding) }
  for Y := 0 to AHeight - 1 do
  begin
    Src := PByte(DWORD_PTR(AFrameBuffer) + DWORD(Y) * DWORD(APitch));
    Move(Src^, Dest^, AWidth * 4);
    Dest := PByte(DWORD_PTR(Dest) + DWORD(AWidth) * 4);
  end;

  { Update the header, then increment FrameCounter atomically }
  Hdr^.Width := AWidth;
  Hdr^.Height := AHeight;
  Hdr^.Stride := AWidth * 4;
  InterlockedIncrement(PInteger(@Hdr^.FrameCounter)^);

  { Fire the event in the callback context - handlers must be fast or
    only copy }
  if Assigned(FOnVideoFrame) then
    FOnVideoFrame(Self, PByte(DWORD_PTR(FShmBase) +
      SizeOf(TFrameBridgeHeader)), AWidth, AHeight, AWidth * 4);
end;

{ Update the audio levels in the header - from the mixer thread. The
  single writes are atomic enough (aligned 4-byte stores). }
procedure TPasLibVlcCrossfadePlayer.BridgeUpdatePeaks(APeakL,
  APeakR: Single);
var
  Hdr: PFrameBridgeHeader;
begin
  if (FShmBase = NIL) then Exit;
  Hdr := PFrameBridgeHeader(FShmBase);
  Hdr^.AudioPeakL := APeakL;
  Hdr^.AudioPeakR := APeakR;
end;

{ Peak (0..1) of one channel in the current mix chunk. AMix points at
  the interleaved LRLRLR buffer (mixer stack), AFrames frames, channel
  0 = left, 1 = right. Called on the mixer thread - read-only access to
  the passed buffer. }
function TPasLibVlcCrossfadePlayer.BridgeChunkPeak(
  AMix: PSmallIntArray; ACanal, AFrames: Integer): Single;
var
  I: Integer;
  V: Integer;
  MaxV: Integer;
begin
  Result := 0.0;
  if (AMix = NIL) or (ACanal < 0) or (ACanal > 1) then Exit;
  if (AFrames <= 0) then Exit;

  MaxV := 0;
  for I := 0 to AFrames - 1 do
  begin
    V := Abs(Integer(AMix^[I * 2 + ACanal]));
    if (V > MaxV) then MaxV := V;
  end;
  if (MaxV > 32767) then MaxV := 32767;
  Result := MaxV / 32767.0;
end;

{ ---- VLC video callbacks (cdecl) ----------------------------------------- }
{ With the bridge enabled, VLC renders as RV32 (RGBA32) directly into
  our plane: lock returns the target address behind the header, unlock
  is called after decoding (nothing to do here), display writes the
  header + counter and fires the event. }

function TPasLibVlcCrossfadePlayer.BridgeVideoLock(opaque: Pointer;
  planes: PVCBPlanes): Pointer;
var
  Hdr: PFrameBridgeHeader;
begin
  Result := NIL;
  if (FShmBase = NIL) or (planes = NIL) then Exit;
  Hdr := PFrameBridgeHeader(FShmBase);
  planes^[0] := Pointer(DWORD_PTR(FShmBase) + SizeOf(TFrameBridgeHeader));
  { Return: the "picture handle" = our base (identifies the buffer) }
  Result := FShmBase;
end;

procedure TPasLibVlcCrossfadePlayer.BridgeVideoUnlock(opaque: Pointer;
  picture: Pointer; planes: PVCBPlanes);
begin
  { After decoding: no action. VLC has filled Plane[0].
    The evaluation happens in the display callback. }
end;

procedure TPasLibVlcCrossfadePlayer.BridgeVideoDisplay(opaque: Pointer;
  picture: Pointer);
var
  Hdr: PFrameBridgeHeader;
begin
  { Frame fully decoded: write the header + increment the counter
    atomically. The pixel data is already in the SHM (lock placed the
    plane there), so no copying is needed - just metadata + event. }

  if (FShmBase = NIL) then Exit;
  Hdr := PFrameBridgeHeader(FShmBase);
  InterlockedIncrement(PInteger(@Hdr^.FrameCounter)^);
  if Assigned(FOnVideoFrame) then
    FOnVideoFrame(Self, PByte(DWORD_PTR(FShmBase) +
      SizeOf(TFrameBridgeHeader)), Hdr^.Width, Hdr^.Height,
      Hdr^.Stride);
end;

end.

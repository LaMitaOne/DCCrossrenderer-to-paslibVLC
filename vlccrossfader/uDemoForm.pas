unit uDemoForm;
{
  ============================================================================
  uDemoForm.pas - VCL demo for PasLibVlcCrossfadePlayer
  ---------------------------------------------------------------------------
  Real, scalable media player layout:

    - FPanelVideo alClient: the video fills all the space when maximized
    - FVisPanel alBottom (64 px, can be hidden via the Visualizer checkbox)
    - FPanelBottom alBottom (290 px): status line, playlist on the left
      (alLeft 280 px), TPageControl on the right (alClient) with 6 tabs:
        1. Transport & Mixer   (buttons, crossfade/volume, bridge switches)
        2. Zoom & Picture      (zoom display, rotation, mirror, B/W,
                                deinterlace + seamless reload)
        3. Video Filters       (10 effect checkboxes + seamless reload)
        4. Overlays            (logo/marquee with X/Y/opacity/font)
        5. Equalizer & Audio   (19 presets, 10 band trackbars, channel,
                                audio delay)
        6. DVD/BD & Stream     (navigation pad, title/chapter/track lists,
                                caching, restream, Chromecast)

    - Mouse wheel zoom directly on the video (ZoomAtPoint at the cursor
      position), drag panning in the zoomed state (PanZoom),
      middle click / reset button calls ResetZoom.

  ALL controls are created purely dynamically (CreateNew, no .dfm).
  Compatible with Delphi 7 to 13 (Win32/Win64): no generics, no
  anonymous methods, no inline-var - classic Object Pascal.
  ============================================================================
}

interface

uses
  Windows, Messages, Classes, SysUtils, Controls, Forms, StdCtrls,
  ExtCtrls, ComCtrls, Dialogs, Graphics,
  PasLibVlcCrossfadePlayer;

type
  { Flicker-free drawing surface: TCustomControl with WM_ERASEBKGND
    interception (Message.Result := 1) - Windows no longer erases the
    background to grey before painting. Everything is drawn into an
    offscreen TBitmap and copied in one pass via Canvas.Draw. }
  TVisPanel = class(TCustomControl)
  private
    procedure WMEraseBkgnd(var Msg: TWMEraseBkgnd); message WM_ERASEBKGND;
  protected
    procedure Paint; override;
  public
    OnPaintHandler: TNotifyEvent;   { form callback for every paint cycle }
    constructor Create(AOwner: TComponent); override;
  end;

  TDemoForm = class(TForm)
  private
    { --- Player --------------------------------------------------------- }
    FXFade     : TPasLibVlcCrossfadePlayer;

    { --- Layout ---------------------------------------------------------- }
    FPanelVideo     : TPanel;         // black video panel (alClient)
    FVisPanel       : TVisPanel;       // waveform/level meter (alBottom 64)
    FPanelBottom    : TPanel;         // bottom bar (alBottom 290)
    FLabelStatus    : TLabel;         // status line (top of the bottom panel)
    FListPlaylist   : TListBox;       // playlist (alLeft 280)
    FPageControl    : TPageControl;   // 6 tabs (alClient)

    { --- Tab 1: Transport & Mixer --------------------------------------- }
    FTabTransport   : TTabSheet;
    FBtnFadePause   : TButton;        // fade pause / resume (toggles)
    FTrackXFade     : TTrackBar;      // 0..8000 ms
    FLabelXFade     : TLabel;
    FTrackVolume    : TTrackBar;      // 0..100 %
    FLabelVolume    : TLabel;
    FChkAudioXFade  : TCheckBox;      // audio crossfade on/off
    FChkVideoXFade  : TCheckBox;      // video crossfade on/off
    FChkVisualizer  : TCheckBox;      // visualizer on/off
    FChkBridge      : TCheckBox;      // shared-memory frame bridge on/off
    FEditBridgeName : TEdit;          // bridge name

    { --- Tab 2: Zoom & Picture ---------------------------------------------- }
    FTabZoom        : TTabSheet;
    FLabelZoom      : TLabel;         // zoom factor display
    FBtnResetZoom   : TButton;        // reset zoom (100 %)
    FCmbRotation    : TComboBox;      // 0/90/180/270 degrees
    FChkMirrorH     : TCheckBox;      // Mirror Horiz
    FChkMirrorV     : TCheckBox;      // Mirror Vert
    FChkBlackWhite  : TCheckBox;      // Black & White (Live)
    FCmbDeint       : TComboBox;      // Deinterlace
    FBtnReloadZoom  : TButton;      // seamless reload of the zoom/picture settings

    { --- Tab 2b: live picture adjustments (TODO 2a/3b) ----------------------------- }
    FChkAdjust      : TCheckBox;      // picture adjustments enabled
    FTrackContrast  : TTrackBar;      // 0..200 (x100), 100 = neutral
    FTrackBrightness: TTrackBar;      // 0..200 (x100), 100 = neutral
    FTrackHue       : TTrackBar;      // 0..360 degrees
    FTrackSaturation: TTrackBar;      // 0..300 (x100), 100 = neutral
    FTrackGamma     : TTrackBar;      // 1..300 (x100), 100 = neutral
    FLabelContrast  : TLabel;
    FLabelBrightness: TLabel;
    FLabelHue       : TLabel;
    FLabelSaturation: TLabel;
    FLabelGamma     : TLabel;

    { --- Tab 3: Video Filters ---------------------------------------------- }
    FTabFilters     : TTabSheet;
    FChkFilterBlur     : TCheckBox;
    FChkFilterSharpen  : TCheckBox;
    FChkFilterSepia    : TCheckBox;
    FChkFilterEdge     : TCheckBox;
    FChkFilterGradient : TCheckBox;
    FChkFilterNoise    : TCheckBox;
    FChkFilterPsychedelic: TCheckBox;
    FChkFilterPosterize: TCheckBox;
    FChkFilterPuzzle   : TCheckBox;
    FChkFilterWave    : TCheckBox;
    FBtnApplyFilters: TButton;        // apply filters (seamless reload)

    { --- Tab 4: Overlays --------------------------------------------------- }
    FTabOverlays    : TTabSheet;
    FChkLogo        : TCheckBox;      // logo enabled
    FBtnLogoLoad    : TButton;        // load logo (PNG)
    FTrackLogoX     : TTrackBar;      // Logo X
    FTrackLogoY     : TTrackBar;      // Logo Y
    FTrackLogoOpacity: TTrackBar;     // Logo Opacity
    FLabelLogoPos   : TLabel;
    FChkMarquee     : TCheckBox;      // marquee text enabled
    FEditMarquee    : TEdit;          // marquee text
    FTrackMarqueeSize: TTrackBar;     // font size
    FLabelMarquee   : TLabel;

    { --- Tab 5: Equalizer & Audio ------------------------------------------ }
    FTabEqualizer   : TTabSheet;
    FChkEqualizer   : TCheckBox;      // equalizer enabled
    FCmbEqPreset    : TComboBox;      // 19 DSP presets
    FEqBars         : array[0..9] of TTrackBar;  { 10 band sliders }
    FEqLabels       : array[0..9] of TLabel;     { band frequencies }
    FCmbAudioChannel: TComboBox;     { Stereo/Mono/Swap/L/R/Dolby }
    FTrackAudioDelay: TTrackBar;      { audio delay (ms) }
    FLabelAudioDelay: TLabel;

    { --- Tab 6: DVD/BD & Stream ------------------------------------------- }
    FTabDvd         : TTabSheet;
    FBtnNavUp       : TButton;        { navigation pad }
    FBtnNavDown     : TButton;
    FBtnNavLeft     : TButton;
    FBtnNavRight    : TButton;
    FBtnNavOk       : TButton;        { OK/Activate }
    FBtnNavMenu     : TButton;        { main menu }
    FLabelTitles     : TLabel;
    FCmbTitles      : TComboBox;      { titles }
    FLabelChapters   : TLabel;
    FCmbChapters    : TComboBox;      { chapters }
    FLabelAudioTracks: TLabel;
    FCmbAudioTracks : TComboBox;      { audio track }
    FLabelSubtitleTracks: TLabel;
    FCmbSubtitleTracks: TComboBox;   { subtitles }
    FBtnLoadSrt     : TButton;        { load SRT }
    FBtnRefreshLists: TButton;        { refresh lists }
    FEditFileCache  : TEdit;          { file cache (ms) }
    FLabelFileCache : TLabel;
    FEditNetCache   : TEdit;          { network cache (ms) }
    FLabelNetCache  : TLabel;
    FChkRestream    : TCheckBox;      { Restream (HTTP/RTSP) }
    FEditRestreamUrl: TEdit;          { restream URL }
    FChkChromecast  : TCheckBox;      { Chromecast }
    FEditChromecastIp: TEdit;         { Chromecast IP }

    { --- shared ----------------------------------------------------------- }
    FOpenDialog     : TOpenDialog;     // file selection
    FTimerVis       : TTimer;         // drawing at ~30 FPS

    { --- mouse interaction on the video (zoom/pan) ------------------------ }
    FDragging       : Boolean;        // left button held
    FDragLastX      : Integer;
    FDragLastY      : Integer;
    FLogoFileName   : string;         // last loaded logo (overlay)

    { --- waveform snapshot (thread-safe) ------------------------------ }
    FVisPeaks       : array[0..511] of Integer;   // peak per column
    FVisPeakCount   : Integer;
    FVisLPeak       : Integer;                     // left peak (0..32767)
    FVisRPeak       : Integer;                     // right peak
    FVisRmsL        : Int64;                       // RMS sum left
    FVisRmsR        : Int64;                       // RMS sum right
    FVisRmsCount    : Integer;                     // samples in the sum
    FVisSpinCount   : Integer;                     // take-over counter
    FCritInitialized: TRTLCriticalSection;        // protects the fields above

    { --- playlist management --------------------------------------------- }
    FPlaylist       : TStrings;       // MRLs (file paths or URLs)
    FCurrentIndex   : Integer;        // current track index

    procedure BuildControls;
    procedure ApplyXFadeTime;
    procedure ApplyVolume;
    procedure UpdateZoomLabel;

    { --- event handlers --------------------------------------------------- }
    procedure FormCreateHandler(Sender: TObject);
    procedure FormDestroyHandler(Sender: TObject);
    procedure FormCanResize(Sender: TObject; var NewWidth, NewHeight: Integer;
      var Resize: Boolean);
    procedure BtnAddFilesClick(Sender: TObject);
    procedure BtnAddStreamClick(Sender: TObject);
    procedure BtnPlayClick(Sender: TObject);
    procedure BtnFadePauseClick(Sender: TObject);
    procedure BtnNextClick(Sender: TObject);
    procedure BtnPrevClick(Sender: TObject);
    procedure BtnStopClick(Sender: TObject);
    procedure TrackXFadeChange(Sender: TObject);
    procedure TrackVolumeChange(Sender: TObject);
    procedure VisPanelPaintHandler(Sender: TObject);
    procedure TimerVisTimer(Sender: TObject);
    procedure ListPlaylistDblClick(Sender: TObject);
    procedure ChkAudioXFadeClick(Sender: TObject);
    procedure ChkVideoXFadeClick(Sender: TObject);
    procedure ChkVisualizerClick(Sender: TObject);
    procedure ChkBridgeClick(Sender: TObject);
    procedure EditBridgeNameExit(Sender: TObject);

    { --- Zoom & Picture (Tab 2) ---------------------------------------------- }
    procedure BtnResetZoomClick(Sender: TObject);
    procedure CmbRotationChange(Sender: TObject);
    procedure ChkMirrorHClick(Sender: TObject);
    procedure ChkMirrorVClick(Sender: TObject);
    procedure ChkBlackWhiteClick(Sender: TObject);
    procedure CmbDeintChange(Sender: TObject);
    procedure ChkAdjustClick(Sender: TObject);
    procedure AdjustTrackChange(Sender: TObject);
    procedure BtnReloadZoomClick(Sender: TObject);

    { --- Video Filters (Tab 3) ---------------------------------------------- }
    procedure AnyFilterClick(Sender: TObject);
    procedure BtnApplyFiltersClick(Sender: TObject);

    { --- Overlays (Tab 4) --------------------------------------------------- }
    procedure ChkLogoClick(Sender: TObject);
    procedure BtnLogoLoadClick(Sender: TObject);
    procedure LogoTrackChange(Sender: TObject);
    procedure ChkMarqueeClick(Sender: TObject);
    procedure EditMarqueeChange(Sender: TObject);
    procedure MarqueeSizeChange(Sender: TObject);

    { --- Equalizer & Audio (Tab 5) ------------------------------------------ }
    procedure ChkEqualizerClick(Sender: TObject);
    procedure CmbEqPresetChange(Sender: TObject);
    procedure EqBandChange(Sender: TObject);
    procedure CmbAudioChannelChange(Sender: TObject);
    procedure TrackAudioDelayChange(Sender: TObject);

    { --- DVD/BD & Stream (Tab 6) ------------------------------------------- }
    procedure NavButtonClick(Sender: TObject);
    procedure BtnRefreshListsClick(Sender: TObject);
    procedure CmbTitlesChange(Sender: TObject);
    procedure CmbChaptersChange(Sender: TObject);
    procedure CmbAudioTracksChange(Sender: TObject);
    procedure CmbSubtitleTracksChange(Sender: TObject);
    procedure BtnLoadSrtClick(Sender: TObject);
    procedure CacheEditExit(Sender: TObject);
    procedure ChkRestreamClick(Sender: TObject);
    procedure EditRestreamUrlExit(Sender: TObject);
    procedure ChkChromecastClick(Sender: TObject);
    procedure EditChromecastIpExit(Sender: TObject);

    { --- player events ---------------------------------------------------- }
    procedure HandleAudioSamples(Sender: TObject;
      Samples: PSmallInt; SampleFrames: Integer);
    procedure HandleFadeOutDone(Sender: TObject; DeckIndex: Integer);
    procedure HandleFadeInDone(Sender: TObject; DeckIndex: Integer);
    procedure HandleCrossfadeDone(Sender: TObject; DeckIndex: Integer);
    procedure HandleDeckError(Sender: TObject; DeckIndex: Integer;
      Mrl: WideString);

    procedure UpdateStatusLine;
    procedure PlayIndex(AIndex: Integer);
    procedure CrossfadeIndex(AIndex: Integer);

    { --- internal helpers ------------------------------------------------- }
    function  VideoLocalMouse(var LocalX, LocalY: Integer): Boolean;
    procedure PanelVideoMouseDown(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);
    procedure PanelVideoMouseMove(Sender: TObject; Shift: TShiftState;
      X, Y: Integer);
    procedure PanelVideoMouseUp(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);
  public
    { mouse interaction directly on the video panel }
    procedure WMMouseWheel(var Msg: TMessage); message WM_MOUSEWHEEL;
    constructor Create(AOwner: TComponent); override;
  end;

var
  DemoForm: TDemoForm;

implementation

{ NO $R directive: this form is 100 % code-created (CreateNew), there is
  no DemoForm.dfm. The constructor wires up OnCreate itself. }

const
  VIS_COLUMNS     = 512;    // waveform columns
  VIS_MAX_SAMPLES = 4096;  // max frames per snapshot evaluation
  TIMER_MS        = 33;    // ~30 FPS
  EQ_BAND_LABELS  : array[0..9] of string = (
    '60 Hz', '170 Hz', '310 Hz', '600 Hz', '1 kHz',
    '3 kHz', '6 kHz', '12 kHz', '14 kHz', '16 kHz');

{ ======================= TVisPanel (flicker-free) ======================== }

constructor TVisPanel.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  ControlStyle := ControlStyle + [csOpaque];   { no system background }
  OnPaintHandler := NIL;
end;

procedure TVisPanel.WMEraseBkgnd(var Msg: TWMEraseBkgnd);
begin
  { suppress background erasing: the paint handler draws the complete
    area (offscreen bitmap) - do nothing here, just acknowledge the
    result. This eliminates the flicker. }
  Msg.Result := 1;
end;

procedure TVisPanel.Paint;
begin
  { the actual drawing (including the offscreen TBitmap) is done by the
    form via the callback - see TDemoForm.VisPanelPaintHandler. NO direct
    Canvas.FillRect BEFORE the handler anymore: the offscreen bitmap
    covers the complete area and is copied in a single pass via
    Canvas.Draw - an additional FillRect would erase the surface twice
    and cause flicker (0 % flicker). Fallback black only when no handler
    is assigned. }
  if Assigned(OnPaintHandler) then
    OnPaintHandler(Self)
  else
  begin
    Canvas.Brush.Color := clBlack;
    Canvas.FillRect(Rect(0, 0, Width, Height));
  end;
end;

{ ======================= form life cycle ============================== }

constructor TDemoForm.Create(AOwner: TComponent);
begin
  { CreateNew instead of Create: form without a .dfm. Wire up OnCreate
    by hand - CreateNew does NOT fire it automatically. }
  OnCreate := FormCreateHandler;
  inherited CreateNew(AOwner);
end;

procedure TDemoForm.FormCreateHandler(Sender: TObject);
begin
  Caption := 'PasLibVlc Crossfade Player Demo';
  Width := 1024;
  Height := 720;
  Position := poScreenCenter;
  Color := clBtnFace;
  OnCanResize := FormCanResize;
  KeyPreview := True;
  InitializeCriticalSection(FCritInitialized);

  FVisPeakCount := 0;
  FVisLPeak := 0;
  FVisRPeak := 0;
  FVisRmsL := 0;
  FVisRmsR := 0;
  FVisRmsCount := 0;
  FVisSpinCount := 0;
  FDragging := False;
  FDragLastX := 0;
  FDragLastY := 0;

  FPlaylist := TStringList.Create;
  FCurrentIndex := -1;
  FLogoFileName := '';

  BuildControls;

  { crossfade player: purely dynamic, no design-time package needed.
    The two internal TPasLibVlcPlayer decks are created lazily on the
    first Play()/CrossfadeTo(). }
  FXFade := TPasLibVlcCrossfadePlayer.Create(Self);
  FXFade.VideoParent := FPanelVideo;         { docking for both decks }
  FXFade.CrossfadeTimeMs := DWORD(FTrackXFade.Position);
  FXFade.FadeOutTimeMs := 1500;
  FXFade.FadeInTimeMs := 1500;
  FXFade.MasterVolume := FTrackVolume.Position / 100.0;
  { sync the switches with the checkboxes (defaults: audio/video
    crossfade on, visualizer off - saves CPU) }
  FXFade.AudioCrossfadeEnabled := FChkAudioXFade.Checked;
  FXFade.VideoCrossfadeEnabled := FChkVideoXFade.Checked;
  FXFade.VisualizerEnabled := FChkVisualizer.Checked;
  FXFade.OnAudioSamples := HandleAudioSamples;
  FXFade.OnFadeOutDone := HandleFadeOutDone;
  FXFade.OnFadeInDone := HandleFadeInDone;
  FXFade.OnCrossfadeDone := HandleCrossfadeDone;
  FXFade.OnDeckError := HandleDeckError;

  { load the 19 classic EQ presets into the combo box (VLC internal
    preset table via GetEqualizerPresetNames) }
  if (FCmbEqPreset <> NIL) then
  begin
    FCmbEqPreset.Items.Clear;
    FXFade.GetEqualizerPresetNames(FCmbEqPreset.Items);
    if (FCmbEqPreset.Items.Count > 0) then
      FCmbEqPreset.ItemIndex := 0;
  end;

  ApplyXFadeTime;
  ApplyVolume;
  UpdateZoomLabel;
  UpdateStatusLine;
end;

procedure TDemoForm.FormDestroyHandler(Sender: TObject);
begin
  { free the player (stop + mixer thread join runs in the destructor) }
  if (FXFade <> NIL) then
  begin
    FXFade.Free;
    FXFade := NIL;
  end;
  FPlaylist.Free;
  DeleteCriticalSection(FCritInitialized);
end;

{ ======================= building the controls ================================= }

procedure TDemoForm.BuildControls;

  { small helpers for the tab controls: create a button }
  function MkBtn(AOwner: TComponent; AParent: TWinControl;
    const ACaption: string; ALeft, ATop, AWidth: Integer;
    AClick: TNotifyEvent): TButton;
  begin
    Result := TButton.Create(AOwner);
    Result.Parent := AParent;
    Result.SetBounds(ALeft, ATop, AWidth, 26);
    Result.Caption := ACaption;
    Result.OnClick := AClick;
  end;

  { create a checkbox }
  function MkChk(AOwner: TComponent; AParent: TWinControl;
    const ACaption: string; ALeft, ATop, AWidth: Integer;
    AClick: TNotifyEvent): TCheckBox;
  begin
    Result := TCheckBox.Create(AOwner);
    Result.Parent := AParent;
    Result.SetBounds(ALeft, ATop, AWidth, 18);
    Result.Caption := ACaption;
    Result.OnClick := AClick;
  end;

  { create a label }
  function MkLbl(AOwner: TComponent; AParent: TWinControl;
    const ACaption: string; ALeft, ATop, AWidth: Integer): TLabel;
  begin
    Result := TLabel.Create(AOwner);
    Result.Parent := AParent;
    Result.SetBounds(ALeft, ATop, AWidth, 16);
    Result.Caption := ACaption;
  end;

var
  TabIdx: Integer;
  I: Integer;
begin
  { the order of the align arrangement matters: set alBottom/alTop
    first, then alClient - the VCL stacks in reverse order.
    We create the video panel (alClient) last. }

  { --- bottom bar (alBottom, 290 px) -------------------------------- }
  FPanelBottom := TPanel.Create(Self);
  FPanelBottom.Parent := Self;
  FPanelBottom.Align := alBottom;
  FPanelBottom.Height := 290;
  FPanelBottom.BevelOuter := bvNone;

  { --- status line at the TOP of the bottom bar -------------------------- }
  FLabelStatus := TLabel.Create(Self);
  FLabelStatus.Parent := FPanelBottom;
  FLabelStatus.Align := alTop;
  FLabelStatus.Height := 20;
  FLabelStatus.Caption := ' Idle - playlist left, tabs right';
  FLabelStatus.Font.Color := clWindowText;

  { --- visualizer (alBottom, 64 px) on FPanelBottom --------------- }
  { flicker-free TVisPanel: WM_ERASEBKGND interception + offscreen bitmap }
  FVisPanel := TVisPanel.Create(Self);
  FVisPanel.Parent := FPanelBottom;
  FVisPanel.Align := alBottom;
  FVisPanel.Height := 64;
  FVisPanel.OnPaintHandler := VisPanelPaintHandler;
  FVisPanel.Visible := False;          { visualizer default OFF }
  DoubleBuffered := True;   { form: additional VCL double buffering }

  { --- playlist on the LEFT inside the bottom bar (alLeft, 280 px) ---------- }
  FListPlaylist := TListBox.Create(Self);
  FListPlaylist.Parent := FPanelBottom;
  FListPlaylist.Align := alLeft;
  FListPlaylist.Width := 280;
  FListPlaylist.ItemHeight := 16;
  FListPlaylist.OnDblClick := ListPlaylistDblClick;

  { --- tab control to the right of it (alClient) ------------------------- }
  FPageControl := TPageControl.Create(Self);
  FPageControl.Parent := FPanelBottom;
  FPageControl.Align := alClient;
  FPageControl.MultiLine := False;

  { ======================================================================
      TAB 1: Transport & Mixer
    ====================================================================== }
  FTabTransport := TTabSheet.Create(Self);
  FTabTransport.PageControl := FPageControl;
  FTabTransport.Caption := 'Transport & Mixer';

  MkBtn(Self, FTabTransport, 'Add Files', 8, 6, 100, BtnAddFilesClick);
  MkBtn(Self, FTabTransport, 'Add Stream URL', 112, 6, 110, BtnAddStreamClick);
  MkBtn(Self, FTabTransport, 'Play', 8, 36, 100, BtnPlayClick);
  MkBtn(Self, FTabTransport, 'Fade Pause/Resume', 112, 36, 110, BtnFadePauseClick);
  MkBtn(Self, FTabTransport, 'Next (Crossfade)', 8, 66, 100, BtnNextClick);
  MkBtn(Self, FTabTransport, 'Prev (Crossfade)', 112, 66, 110, BtnPrevClick);
  MkBtn(Self, FTabTransport, 'Stop', 8, 96, 100, BtnStopClick);

  { crossfade duration 0..8000 ms }
  FLabelXFade := MkLbl(Self, FTabTransport,
    'Crossfade duration: 4000 ms', 240, 8, 200);
  FTrackXFade := TTrackBar.Create(Self);
  FTrackXFade.Parent := FTabTransport;
  FTrackXFade.SetBounds(240, 24, 200, 36);
  FTrackXFade.Min := 0;
  FTrackXFade.Max := 8000;
  FTrackXFade.Position := 4000;
  FTrackXFade.Frequency := 1000;
  FTrackXFade.OnChange := TrackXFadeChange;

  { Volume 0..100 % }
  FLabelVolume := MkLbl(Self, FTabTransport, 'Volume: 100 %', 240, 64, 200);
  FTrackVolume := TTrackBar.Create(Self);
  FTrackVolume.Parent := FTabTransport;
  FTrackVolume.SetBounds(240, 80, 200, 36);
  FTrackVolume.Min := 0;
  FTrackVolume.Max := 100;
  FTrackVolume.Position := 100;
  FTrackVolume.Frequency := 10;
  FTrackVolume.OnChange := TrackVolumeChange;

  { switches: the field assignment is mandatory - otherwise the
    FormCreate code would dereference NIL later (FChk*.Checked / handlers). }
  FChkAudioXFade := MkChk(Self, FTabTransport, 'Audio Crossfade',
    460, 8, 116, ChkAudioXFadeClick);
  FChkAudioXFade.Checked := True;     { audio crossfade default ON }
  FChkVideoXFade := MkChk(Self, FTabTransport, 'Video Crossfade',
    460, 28, 116, ChkVideoXFadeClick);
  FChkVideoXFade.Checked := True;     { video crossfade default ON }
  FChkVisualizer := MkChk(Self, FTabTransport, 'Visualizer', 460, 48, 116,
    ChkVisualizerClick);
  FChkVisualizer.Checked := False;   { visualizer default OFF }

  { Shared-Memory Frame-Bridge }
  FChkBridge := MkChk(Self, FTabTransport, 'Shared-memory frame bridge',
    460, 68, 210, ChkBridgeClick);
  FChkBridge.Checked := False;       { bridge default OFF }
  MkLbl(Self, FTabTransport, 'Bridge name:', 460, 90, 100);
  FEditBridgeName := TEdit.Create(Self);
  FEditBridgeName.Parent := FTabTransport;
  FEditBridgeName.SetBounds(460, 106, 210, 22);
  FEditBridgeName.Text := 'Local\PasLibVlcFrameBridge';
  FEditBridgeName.OnExit := EditBridgeNameExit;

  { file dialog }
  FOpenDialog := TOpenDialog.Create(Self);
  FOpenDialog.Title := 'Add audio/video files';
  FOpenDialog.Options := [ofAllowMultiSelect, ofFileMustExist, ofHideReadOnly];
  FOpenDialog.Filter :=
    'All media files (*.mp3;*.wav;*.flac;*.ogg;*.mp4;*.mkv;*.avi;*.webm)|' +
    '*.mp3;*.wav;*.flac;*.ogg;*.m4a;*.aac;*.mp4;*.mkv;*.avi;*.mov;*.webm|' +
    'Audio (*.mp3;*.wav;*.flac;*.ogg;*.m4a;*.aac)|' +
    '*.mp3;*.wav;*.flac;*.ogg;*.m4a;*.aac|' +
    'Video (*.mp4;*.mkv;*.avi;*.mov;*.webm)|' +
    '*.mp4;*.mkv;*.avi;*.mov;*.webm|' +
    'All files (*.*)|*.*';

  { visuals timer ~30 FPS }
  FTimerVis := TTimer.Create(Self);
  FTimerVis.Interval := TIMER_MS;
  FTimerVis.OnTimer := TimerVisTimer;
  FTimerVis.Enabled := False;

  { ======================================================================
      TAB 2: Zoom & Picture
    ====================================================================== }
  FTabZoom := TTabSheet.Create(Self);
  FTabZoom.PageControl := FPageControl;
  FTabZoom.Caption := 'Zoom & Picture';

  FLabelZoom := MkLbl(Self, FTabZoom, 'Zoom: 100 % (mouse wheel on the video,' +
    ' middle click = reset)', 8, 8, 400);
  FBtnResetZoom := MkBtn(Self, FTabZoom, 'Reset Zoom (100%)', 8, 26, 130,
    BtnResetZoomClick);

  MkLbl(Self, FTabZoom, 'Rotation:', 8, 64, 60);
  FCmbRotation := TComboBox.Create(Self);
  FCmbRotation.Parent := FTabZoom;
  FCmbRotation.SetBounds(8, 80, 100, 22);
  FCmbRotation.Style := csDropDownList;
  FCmbRotation.Items.Add('0');
  FCmbRotation.Items.Add('90');
  FCmbRotation.Items.Add('180');
  FCmbRotation.Items.Add('270');
  FCmbRotation.ItemIndex := 0;
  FCmbRotation.OnChange := CmbRotationChange;

  FChkMirrorH := MkChk(Self, FTabZoom, 'Mirror Horiz', 130, 64, 110,
    ChkMirrorHClick);
  FChkMirrorV := MkChk(Self, FTabZoom, 'Mirror Vert', 130, 84, 110,
    ChkMirrorVClick);
  FChkBlackWhite := MkChk(Self, FTabZoom, 'Black & White (Live)', 250, 64,
    140, ChkBlackWhiteClick);
  FBtnReloadZoom := MkBtn(Self, FTabZoom, 'Reload (Seamless)', 252, 112,
    200, BtnReloadZoomClick);

  MkLbl(Self, FTabZoom, 'Deinterlace:', 8, 112, 80);
  FCmbDeint := TComboBox.Create(Self);
  FCmbDeint.Parent := FTabZoom;
  FCmbDeint.SetBounds(8, 128, 100, 22);
  FCmbDeint.Style := csDropDownList;
  FCmbDeint.Items.Add('Off');
  FCmbDeint.Items.Add('blend');
  FCmbDeint.Items.Add('bob');
  FCmbDeint.Items.Add('yadif');
  FCmbDeint.Items.Add('yadif2x');
  FCmbDeint.Items.Add('x');
  FCmbDeint.ItemIndex := 0;
  FCmbDeint.OnChange := CmbDeintChange;

  { --- live picture adjustments (TODO 2a/3b): effective immediately without reload ------- }
  FChkAdjust := MkChk(Self, FTabZoom, 'Picture adjustments', 130, 112, 110,
    ChkAdjustClick);
  FChkAdjust.Checked := False;      { default: adjustments off = neutral }

  FLabelContrast := MkLbl(Self, FTabZoom, 'Contrast: 1.00', 8, 152, 110);
  FTrackContrast := TTrackBar.Create(Self);
  FTrackContrast.Parent := FTabZoom;
  FTrackContrast.SetBounds(8, 166, 110, 26);
  FTrackContrast.Min := 0;
  FTrackContrast.Max := 200;          { 0.00..2.00, 100 = neutral }
  FTrackContrast.Position := 100;
  FTrackContrast.OnChange := AdjustTrackChange;

  FLabelBrightness := MkLbl(Self, FTabZoom, 'Brightness: 1.00',
    130, 152, 110);
  FTrackBrightness := TTrackBar.Create(Self);
  FTrackBrightness.Parent := FTabZoom;
  FTrackBrightness.SetBounds(130, 166, 110, 26);
  FTrackBrightness.Min := 0;
  FTrackBrightness.Max := 200;        { 0.00..2.00, 100 = neutral }
  FTrackBrightness.Position := 100;
  FTrackBrightness.OnChange := AdjustTrackChange;

  FLabelHue := MkLbl(Self, FTabZoom, 'Hue: 0', 252, 152, 110);
  FTrackHue := TTrackBar.Create(Self);
  FTrackHue.Parent := FTabZoom;
  FTrackHue.SetBounds(252, 166, 110, 26);
  FTrackHue.Min := 0;
  FTrackHue.Max := 360;              { degrees, 0 = neutral }
  FTrackHue.Position := 0;
  FTrackHue.OnChange := AdjustTrackChange;

  FLabelSaturation := MkLbl(Self, FTabZoom, 'Saturation: 1.00',
    8, 196, 110);
  FTrackSaturation := TTrackBar.Create(Self);
  FTrackSaturation.Parent := FTabZoom;
  FTrackSaturation.SetBounds(8, 210, 110, 26);
  FTrackSaturation.Min := 0;
  FTrackSaturation.Max := 300;        { 0.00..3.00, 100 = neutral }
  FTrackSaturation.Position := 100;
  FTrackSaturation.OnChange := AdjustTrackChange;

  FLabelGamma := MkLbl(Self, FTabZoom, 'Gamma: 1.00', 130, 196, 110);
  FTrackGamma := TTrackBar.Create(Self);
  FTrackGamma.Parent := FTabZoom;
  FTrackGamma.SetBounds(130, 210, 110, 26);
  FTrackGamma.Min := 1;               { 0.01..3.00, 100 = neutral }
  FTrackGamma.Max := 300;
  FTrackGamma.Position := 100;
  FTrackGamma.OnChange := AdjustTrackChange;

  { ======================================================================
      TAB 3: Video Filters
    ====================================================================== }
  FTabFilters := TTabSheet.Create(Self);
  FTabFilters.PageControl := FPageControl;
  FTabFilters.Caption := 'Video Filters';

  FChkFilterBlur := MkChk(Self, FTabFilters, 'Blur', 8, 8, 100,
    AnyFilterClick);
  FChkFilterSharpen := MkChk(Self, FTabFilters, 'Sharpen', 8, 28, 100,
    AnyFilterClick);
  FChkFilterSepia := MkChk(Self, FTabFilters, 'Sepia', 8, 48, 100,
    AnyFilterClick);
  FChkFilterEdge := MkChk(Self, FTabFilters, 'Edge', 8, 68, 100,
    AnyFilterClick);
  FChkFilterGradient := MkChk(Self, FTabFilters, 'Gradient', 8, 88, 100,
    AnyFilterClick);
  FChkFilterNoise := MkChk(Self, FTabFilters, 'Noise', 118, 8, 100,
    AnyFilterClick);
  FChkFilterPsychedelic := MkChk(Self, FTabFilters, 'Psychedelic', 118, 28,
    100, AnyFilterClick);
  FChkFilterPosterize := MkChk(Self, FTabFilters, 'Posterize', 118, 48,
    100, AnyFilterClick);
  FChkFilterPuzzle := MkChk(Self, FTabFilters, 'Puzzle', 118, 68, 100,
    AnyFilterClick);
  FChkFilterWave := MkChk(Self, FTabFilters, 'Wave', 118, 88, 100,
    AnyFilterClick);

  FBtnApplyFilters := MkBtn(Self, FTabFilters, 'Apply filters' +
    ' (Seamless Reload)', 228, 8, 200, BtnApplyFiltersClick);

  { ======================================================================
      TAB 4: Overlays
    ====================================================================== }
  FTabOverlays := TTabSheet.Create(Self);
  FTabOverlays.PageControl := FPageControl;
  FTabOverlays.Caption := 'Overlays';

  FChkLogo := MkChk(Self, FTabOverlays, 'Logo', 8, 8, 90,
    ChkLogoClick);
  FBtnLogoLoad := MkBtn(Self, FTabOverlays, 'Load logo (PNG)', 100, 6, 130,
    BtnLogoLoadClick);

  FLabelLogoPos := MkLbl(Self, FTabOverlays,
    'Logo X / Y / opacity:', 8, 48, 220);
  FTrackLogoX := TTrackBar.Create(Self);
  FTrackLogoX.Parent := FTabOverlays;
  FTrackLogoX.SetBounds(8, 62, 100, 30);
  FTrackLogoX.Min := 0;
  FTrackLogoX.Max := 1000;
  FTrackLogoX.Position := 20;
  FTrackLogoX.OnChange := LogoTrackChange;
  FTrackLogoY := TTrackBar.Create(Self);
  FTrackLogoY.Parent := FTabOverlays;
  FTrackLogoY.SetBounds(112, 62, 100, 30);
  FTrackLogoY.Min := 0;
  FTrackLogoY.Max := 1000;
  FTrackLogoY.Position := 20;
  FTrackLogoY.OnChange := LogoTrackChange;
  FTrackLogoOpacity := TTrackBar.Create(Self);
  FTrackLogoOpacity.Parent := FTabOverlays;
  FTrackLogoOpacity.SetBounds(216, 62, 100, 30);
  FTrackLogoOpacity.Min := 0;
  FTrackLogoOpacity.Max := 255;
  FTrackLogoOpacity.Position := 255;
  FTrackLogoOpacity.OnChange := LogoTrackChange;

  FChkMarquee := MkChk(Self, FTabOverlays, 'Marquee text', 8, 108, 100,
    ChkMarqueeClick);
  FEditMarquee := TEdit.Create(Self);
  FEditMarquee.Parent := FTabOverlays;
  FEditMarquee.SetBounds(110, 106, 200, 22);
  FEditMarquee.Text := 'PasLibVlc Crossfade Player';
  FEditMarquee.OnChange := EditMarqueeChange;
  FLabelMarquee := MkLbl(Self, FTabOverlays, 'Font size:', 8, 140, 100);
  FTrackMarqueeSize := TTrackBar.Create(Self);
  FTrackMarqueeSize.Parent := FTabOverlays;
  FTrackMarqueeSize.SetBounds(8, 154, 180, 30);
  FTrackMarqueeSize.Min := 8;
  FTrackMarqueeSize.Max := 72;
  FTrackMarqueeSize.Position := 24;
  FTrackMarqueeSize.OnChange := MarqueeSizeChange;

  { ======================================================================
      TAB 5: Equalizer & Audio
    ====================================================================== }
  FTabEqualizer := TTabSheet.Create(Self);
  FTabEqualizer.PageControl := FPageControl;
  FTabEqualizer.Caption := 'Equalizer & Audio';

  FChkEqualizer := MkChk(Self, FTabEqualizer, 'Equalizer', 8, 8, 110,
    ChkEqualizerClick);
  MkLbl(Self, FTabEqualizer, 'Preset:', 130, 10, 40);
  FCmbEqPreset := TComboBox.Create(Self);
  FCmbEqPreset.Parent := FTabEqualizer;
  FCmbEqPreset.SetBounds(170, 6, 160, 22);
  FCmbEqPreset.Style := csDropDownList;
  FCmbEqPreset.OnChange := CmbEqPresetChange;

  { 10 vertical band sliders: -20..+20 dB, vertical (Vertical = True) }
for I := 0 to 9 do
begin
  FEqBars[I] := TTrackBar.Create(Self);
  FEqBars[I].Parent := FTabEqualizer;
  FEqBars[I].Orientation := trVertical;
  FEqBars[I].SetBounds(8 + I * 42, 40, 40, 115);
  FEqBars[I].Min := -20;
  FEqBars[I].Max := 20;
  FEqBars[I].Position := 0;
  FEqBars[I].OnChange := EqBandChange;
  FEqBars[I].Tag := I;
  FEqLabels[I] := MkLbl(Self, FTabEqualizer,
    EQ_BAND_LABELS[I], 8 + I * 42, 160, 42);
end;

  MkLbl(Self, FTabEqualizer, 'Audio channel:', 450, 10, 80);
  FCmbAudioChannel := TComboBox.Create(Self);
  FCmbAudioChannel.Parent := FTabEqualizer;
  FCmbAudioChannel.SetBounds(450, 26, 130, 22);
  FCmbAudioChannel.Style := csDropDownList;
  FCmbAudioChannel.Items.Add('Stereo');
  FCmbAudioChannel.Items.Add('Mono');
  FCmbAudioChannel.Items.Add('Swap L/R');
  FCmbAudioChannel.Items.Add('Only Left');
  FCmbAudioChannel.Items.Add('Only Right');
  FCmbAudioChannel.Items.Add('Dolby');
  FCmbAudioChannel.ItemIndex := 0;
  FCmbAudioChannel.OnChange := CmbAudioChannelChange;

  FLabelAudioDelay := MkLbl(Self, FTabEqualizer, 'Audio delay: 0 ms',
    450, 56, 160);
  FTrackAudioDelay := TTrackBar.Create(Self);
  FTrackAudioDelay.Parent := FTabEqualizer;
  FTrackAudioDelay.SetBounds(450, 70, 200, 36);
  FTrackAudioDelay.Min := -10000;
  FTrackAudioDelay.Max := 10000;
  FTrackAudioDelay.Position := 0;
  FTrackAudioDelay.Frequency := 500;
  FTrackAudioDelay.OnChange := TrackAudioDelayChange;

  { ======================================================================
      TAB 6: DVD/BD & Stream
    ====================================================================== }
  FTabDvd := TTabSheet.Create(Self);
  FTabDvd.PageControl := FPageControl;
  FTabDvd.Caption := 'DVD / BD & Stream';

  { navigation pad }
  FBtnNavUp := MkBtn(Self, FTabDvd, 'Up', 60, 6, 80, NavButtonClick);
  FBtnNavDown := MkBtn(Self, FTabDvd, 'Down', 60, 62, 80, NavButtonClick);
  FBtnNavLeft := MkBtn(Self, FTabDvd, 'Left', 8, 34, 80, NavButtonClick);
  FBtnNavRight := MkBtn(Self, FTabDvd, 'Right', 112, 34, 80, NavButtonClick);
  FBtnNavOk := MkBtn(Self, FTabDvd, 'OK/Activate', 60, 34, 80, NavButtonClick);
  FBtnNavMenu := MkBtn(Self, FTabDvd, 'Main menu', 200, 34, 100,
    NavButtonClick);

  { titles/chapters/tracks }
  FLabelTitles := MkLbl(Self, FTabDvd, 'Titles:', 200, 6, 40);
  FCmbTitles := TComboBox.Create(Self);
  FCmbTitles.Parent := FTabDvd;
  FCmbTitles.SetBounds(240, 2, 140, 22);
  FCmbTitles.Style := csDropDownList;
  FCmbTitles.OnChange := CmbTitlesChange;

  FLabelChapters := MkLbl(Self, FTabDvd, 'Chapters:', 200, 62, 48);
  FCmbChapters := TComboBox.Create(Self);
  FCmbChapters.Parent := FTabDvd;
  FCmbChapters.SetBounds(240, 58, 140, 22);
  FCmbChapters.Style := csDropDownList;
  FCmbChapters.OnChange := CmbChaptersChange;

  FLabelAudioTracks := MkLbl(Self, FTabDvd, 'Audio track:', 390, 6, 70);
  FCmbAudioTracks := TComboBox.Create(Self);
  FCmbAudioTracks.Parent := FTabDvd;
  FCmbAudioTracks.SetBounds(390, 22, 180, 22);
  FCmbAudioTracks.Style := csDropDownList;
  FCmbAudioTracks.OnChange := CmbAudioTracksChange;

  FLabelSubtitleTracks := MkLbl(Self, FTabDvd, 'Subtitles:', 390, 50, 70);
  FCmbSubtitleTracks := TComboBox.Create(Self);
  FCmbSubtitleTracks.Parent := FTabDvd;
  FCmbSubtitleTracks.SetBounds(390, 66, 180, 22);
  FCmbSubtitleTracks.Style := csDropDownList;
  FCmbSubtitleTracks.OnChange := CmbSubtitleTracksChange;

  FBtnLoadSrt := MkBtn(Self, FTabDvd, 'Load SRT', 390, 94, 100,
    BtnLoadSrtClick);
  FBtnRefreshLists := MkBtn(Self, FTabDvd, 'Refresh lists', 496, 94,
    120, BtnRefreshListsClick);

  { Caching / Restream / Chromecast }
  FLabelFileCache := MkLbl(Self, FTabDvd, 'File cache (ms):', 8, 100, 100);
  FEditFileCache := TEdit.Create(Self);
  FEditFileCache.Parent := FTabDvd;
  FEditFileCache.SetBounds(8, 116, 70, 22);
  FEditFileCache.Text := '300';
  FEditFileCache.OnExit := CacheEditExit;

  FLabelNetCache := MkLbl(Self, FTabDvd, 'Network cache (ms):', 90, 100, 120);
  FEditNetCache := TEdit.Create(Self);
  FEditNetCache.Parent := FTabDvd;
  FEditNetCache.SetBounds(90, 116, 80, 22);
  FEditNetCache.Text := '1000';
  FEditNetCache.OnExit := CacheEditExit;

  FChkRestream := MkChk(Self, FTabDvd, 'Restream (HTTP/RTSP)', 190, 100,
    140, ChkRestreamClick);
  FEditRestreamUrl := TEdit.Create(Self);
  FEditRestreamUrl.Parent := FTabDvd;
  FEditRestreamUrl.SetBounds(190, 116, 180, 22);
  FEditRestreamUrl.Text := '';
  FEditRestreamUrl.OnExit := EditRestreamUrlExit;

  FChkChromecast := MkChk(Self, FTabDvd, 'Chromecast', 390, 100, 90,
    ChkChromecastClick);
  FEditChromecastIp := TEdit.Create(Self);
  FEditChromecastIp.Parent := FTabDvd;
  FEditChromecastIp.SetBounds(390, 116, 120, 22);
  FEditChromecastIp.Text := '';
  FEditChromecastIp.OnExit := EditChromecastIpExit;

  { --- video panel LAST as alClient: fills all the remaining space --- }
  { created AFTER all alBottom/alTop elements so the align order is
    correct: FPanelBottom (alBottom) was created first, now the client
    panel - it automatically fills everything when maximized. }
  FPanelVideo := TPanel.Create(Self);
  FPanelVideo.Parent := Self;
  FPanelVideo.Color := clBlack;
  FPanelVideo.BevelOuter := bvNone;
  FPanelVideo.Align := alClient;
  FPanelVideo.Caption := '';
  { mouse interaction for zoom (mouse wheel via the form's WMMouseWheel)
    and drag panning directly on the video panel }
  FPanelVideo.OnMouseDown := PanelVideoMouseDown;
  FPanelVideo.OnMouseMove := PanelVideoMouseMove;
  FPanelVideo.OnMouseUp := PanelVideoMouseUp;

  TabIdx := FPageControl.TabIndex;  { layout order ok - reference only }
end;

{ ======================= Playlist ======================================= }

procedure TDemoForm.BtnAddFilesClick(Sender: TObject);
var
  I: Integer;
begin
  if FOpenDialog.Execute then
  begin
    for I := 0 to FOpenDialog.Files.Count - 1 do
    begin
      FPlaylist.Add(FOpenDialog.Files[I]);
      FListPlaylist.Items.Add(ExtractFileName(FOpenDialog.Files[I]));
    end;
    if (FCurrentIndex < 0) and (FPlaylist.Count > 0) then
    begin
      FListPlaylist.ItemIndex := 0;
      FCurrentIndex := 0;
    end;
    UpdateStatusLine;
  end;
end;

procedure TDemoForm.BtnAddStreamClick(Sender: TObject);
var
  Url: string;
begin
  Url := 'http://';
  if InputQuery('Add stream URL',
    'URL (http/rtsp/udp/mms):', Url) then
  begin
    if (Trim(Url) <> '') then
    begin
      FPlaylist.Add(Url);
      FListPlaylist.Items.Add(Url);
      if (FCurrentIndex < 0) then
      begin
        FListPlaylist.ItemIndex := 0;
        FCurrentIndex := 0;
      end;
      UpdateStatusLine;
    end;
  end;
end;

procedure TDemoForm.ListPlaylistDblClick(Sender: TObject);
begin
  if (FListPlaylist.ItemIndex >= 0) then
    PlayIndex(FListPlaylist.ItemIndex);
end;

{ ======================= Transport ======================================= }

procedure TDemoForm.PlayIndex(AIndex: Integer);
begin
  if (AIndex < 0) or (AIndex >= FPlaylist.Count) then Exit;
  FCurrentIndex := AIndex;
  FListPlaylist.ItemIndex := AIndex;
  FXFade.Play(FPlaylist[AIndex]);
  FBtnFadePause.Caption := 'Fade Pause';
  UpdateStatusLine;
end;

procedure TDemoForm.CrossfadeIndex(AIndex: Integer);
begin
  if (AIndex < 0) or (AIndex >= FPlaylist.Count) then Exit;
  FCurrentIndex := AIndex;
  FListPlaylist.ItemIndex := AIndex;
  FXFade.CrossfadeTo(FPlaylist[AIndex]);
  FBtnFadePause.Caption := 'Fade Pause';
  UpdateStatusLine;
end;

procedure TDemoForm.BtnPlayClick(Sender: TObject);
begin
  if (FCurrentIndex < 0) and (FPlaylist.Count > 0) then
    FCurrentIndex := 0;
  if (FCurrentIndex >= 0) then
    PlayIndex(FCurrentIndex)
  else
    UpdateStatusLine;
end;

procedure TDemoForm.BtnFadePauseClick(Sender: TObject);
begin
  if FXFade.IsPaused then
  begin
    FXFade.ResumeWithFadeIn;
    FBtnFadePause.Caption := 'Fade Pause';
  end
  else
  begin
    FXFade.FadeOutAndPause;    { 1500 ms ramp, the pause arrives via the event }
    FBtnFadePause.Caption := 'Fade Resume';
  end;
  UpdateStatusLine;
end;

procedure TDemoForm.BtnNextClick(Sender: TObject);
var
  Next: Integer;
begin
  if FPlaylist.Count = 0 then Exit;
  Next := FCurrentIndex + 1;
  if (Next >= FPlaylist.Count) then Next := 0;
  CrossfadeIndex(Next);
end;

procedure TDemoForm.BtnPrevClick(Sender: TObject);
var
  Prev: Integer;
begin
  if FPlaylist.Count = 0 then Exit;
  Prev := FCurrentIndex - 1;
  if (Prev < 0) then Prev := FPlaylist.Count - 1;
  CrossfadeIndex(Prev);
end;

procedure TDemoForm.BtnStopClick(Sender: TObject);
begin
  FXFade.Stop;
  FBtnFadePause.Caption := 'Fade Pause';
  UpdateStatusLine;
end;

{ ======================= TrackBars ====================================== }

procedure TDemoForm.ApplyXFadeTime;
begin
  if (FXFade <> NIL) then
    FXFade.CrossfadeTimeMs := DWORD(FTrackXFade.Position);
  if (FLabelXFade <> NIL) then
    FLabelXFade.Caption := Format('Crossfade duration: %d ms',
      [FTrackXFade.Position]);
end;

procedure TDemoForm.ApplyVolume;
begin
  if (FXFade <> NIL) then
    FXFade.MasterVolume := FTrackVolume.Position / 100.0;
  if (FLabelVolume <> NIL) then
    FLabelVolume.Caption := Format('Volume: %d %%',
      [FTrackVolume.Position]);
end;

procedure TDemoForm.TrackXFadeChange(Sender: TObject);
begin
  ApplyXFadeTime;
end;

procedure TDemoForm.TrackVolumeChange(Sender: TObject);
begin
  ApplyVolume;
end;

{ ======================= audio tap (mixer thread) ====================== }
{ only copies peaks/RMS into the snapshot fields - NO VCL calls! }

procedure TDemoForm.HandleAudioSamples(Sender: TObject;
  Samples: PSmallInt; SampleFrames: Integer);
type
  TSmallIntArray = array[0..(MaxInt div SizeOf(SmallInt)) - 1] of SmallInt;
var
  Arr: PSmallIntArray;
  I, Step, Col: Integer;
  AbsL, AbsR: Integer;
begin
  if (SampleFrames <= 0) then Exit;
  if (SampleFrames > VIS_MAX_SAMPLES) then
    SampleFrames := VIS_MAX_SAMPLES;
  Arr := PSmallIntArray(Samples);

  EnterCriticalSection(FCritInitialized);
  try
    { take every VIS_COLUMNS-th column; with Step > 1 we stay below
      512 evaluations per call }
    Step := SampleFrames div VIS_COLUMNS;
    if (Step < 1) then Step := 1;
    I := 0;
    Col := 0;
    while (I < SampleFrames) and (Col < VIS_COLUMNS) do
    begin
      AbsL := Abs(Integer(Arr^[I * 2]));
      AbsR := Abs(Integer(Arr^[I * 2 + 1]));
      if (AbsL > FVisPeaks[Col]) then FVisPeaks[Col] := AbsL;
      if (AbsL > FVisLPeak) then FVisLPeak := AbsL;
      if (AbsR > FVisRPeak) then FVisRPeak := AbsR;
      Inc(FVisRmsL, Int64(AbsL) * AbsL);
      Inc(FVisRmsR, Int64(AbsR) * AbsR);
      Inc(FVisRmsCount);
      Inc(I, Step);
      Inc(Col);
    end;
    if (Col > FVisPeakCount) then FVisPeakCount := Col;
    Inc(FVisSpinCount);
  finally
    LeaveCriticalSection(FCritInitialized);
  end;
end;

{ ======================= visuals timer (VCL thread) ==================== }

procedure TDemoForm.TimerVisTimer(Sender: TObject);
begin
  { repaint at 30 FPS - even without new samples (peak decay) }
  if (FVisPanel <> NIL) and FVisPanel.Visible then
    FVisPanel.Invalidate;
  if Assigned(FXFade) then
    UpdateStatusLine;
end;

{ ======================= switch handlers (VCL thread) ================== }

procedure TDemoForm.ChkAudioXFadeClick(Sender: TObject);
begin
  if (FXFade <> NIL) then
    FXFade.AudioCrossfadeEnabled := FChkAudioXFade.Checked;
end;

procedure TDemoForm.ChkVideoXFadeClick(Sender: TObject);
begin
  if (FXFade <> NIL) then
    FXFade.VideoCrossfadeEnabled := FChkVideoXFade.Checked;
end;

procedure TDemoForm.ChkVisualizerClick(Sender: TObject);
begin
  if (FXFade <> NIL) then
    FXFade.VisualizerEnabled := FChkVisualizer.Checked;
  { visualizer off: stop the timer AND hide the drawing surface - the
    video window then gets even more space (the layout collapses) }
  if (FTimerVis <> NIL) then
    FTimerVis.Enabled := FChkVisualizer.Checked;
  if (FVisPanel <> NIL) then
  begin
    FVisPanel.Visible := FChkVisualizer.Checked;
    if (not FChkVisualizer.Checked) then
    begin
      EnterCriticalSection(FCritInitialized);
      try
        FillChar(FVisPeaks, SizeOf(FVisPeaks), 0);
        FVisLPeak := 0;
        FVisRPeak := 0;
        FVisRmsL := 0;
        FVisRmsR := 0;
        FVisRmsCount := 0;
      finally
        LeaveCriticalSection(FCritInitialized);
      end;
    end;
  end;
end;

{ frame bridge switch }
procedure TDemoForm.ChkBridgeClick(Sender: TObject);
begin
  if (FXFade <> NIL) then
    FXFade.FrameBridgeEnabled := FChkBridge.Checked;
end;

procedure TDemoForm.EditBridgeNameExit(Sender: TObject);
begin
  if (FXFade <> NIL) and (Trim(FEditBridgeName.Text) <> '') then
    FXFade.FrameBridgeName := FEditBridgeName.Text;
end;

{ ======================= Zoom & Picture (Tab 2) ============================ }

procedure TDemoForm.UpdateZoomLabel;
begin
  if (FLabelZoom <> NIL) then
    FLabelZoom.Caption := Format('Zoom: %d %% (mouse wheel on the video,' +
      ' middle click = reset)', [Round(FXFade.ZoomScale * 100)]);
end;

procedure TDemoForm.BtnResetZoomClick(Sender: TObject);
begin
  if (FXFade <> NIL) then
    FXFade.ResetZoom;
  UpdateZoomLabel;
end;

procedure TDemoForm.CmbRotationChange(Sender: TObject);
begin
  if (FXFade <> NIL) and (FCmbRotation.ItemIndex >= 0) then
    FXFade.VideoRotation := StrToIntDef(FCmbRotation.Text, 0);
end;

procedure TDemoForm.ChkMirrorHClick(Sender: TObject);
begin
  if (FXFade <> NIL) then
    FXFade.MirrorHoriz := FChkMirrorH.Checked;
end;

procedure TDemoForm.ChkMirrorVClick(Sender: TObject);
begin
  if (FXFade <> NIL) then
    FXFade.MirrorVert := FChkMirrorV.Checked;
end;

procedure TDemoForm.ChkBlackWhiteClick(Sender: TObject);
begin
  if (FXFade <> NIL) then
    FXFade.FilterBlackAndWhite := FChkBlackWhite.Checked;
end;

procedure TDemoForm.CmbDeintChange(Sender: TObject);
begin
  if (FXFade = NIL) then Exit;
  { index 0 = 'Off' -> empty mode (deinterlace off) }
  if (FCmbDeint.ItemIndex <= 0) then
    FXFade.DeinterlaceMode := ''
  else
    FXFade.DeinterlaceMode := FCmbDeint.Text;
end;

procedure TDemoForm.BtnReloadZoomClick(Sender: TObject);
begin
  if (FXFade = NIL) then Exit;
  { push ALL picture settings of this tab to the player, then
    re-open the current media with a 150 ms seamless crossfade -
    the same primitive the filters tab uses, so every setting is
    guaranteed re-applied from scratch }
  CmbRotationChange(NIL);
  ChkMirrorHClick(NIL);
  ChkMirrorVClick(NIL);
  ChkBlackWhiteClick(NIL);
  CmbDeintChange(NIL);
  ChkAdjustClick(NIL);   { enable switch + all adjustment values }
  FXFade.ReloadCurrentWithFilters;   { 150 ms seamless crossfade reload }
end;

{ --- live picture adjustments (TODO 2a/3b): active immediately, no reload ---------- }

procedure TDemoForm.ChkAdjustClick(Sender: TObject);
begin
  if (FXFade = NIL) then Exit;
  { switching on: push the trackbar values to VLC immediately }
  FXFade.VideoAdjustEnabled := FChkAdjust.Checked;
  if FChkAdjust.Checked then
    AdjustTrackChange(NIL);   { apply all values }
end;

procedure TDemoForm.AdjustTrackChange(Sender: TObject);
begin
  if (FXFade = NIL) then Exit;

  { convert the trackbar values (x100) into floats and set them live -
    even while the switch is still off (the values are applied when it
    is enabled; SetVideo* are no-ops without enable). }
  FXFade.VideoContrast := FTrackContrast.Position / 100.0;
  FXFade.VideoBrightness := FTrackBrightness.Position / 100.0;
  FXFade.VideoHue := FTrackHue.Position;
  FXFade.VideoSaturation := FTrackSaturation.Position / 100.0;
  FXFade.VideoGamma := FTrackGamma.Position / 100.0;

  { update the labels live }
  FLabelContrast.Caption := Format('Contrast: %n',
    [FTrackContrast.Position / 100.0]);
  FLabelBrightness.Caption := Format('Brightness: %n',
    [FTrackBrightness.Position / 100.0]);
  FLabelHue.Caption := Format('Hue: %d', [FTrackHue.Position]);
  FLabelSaturation.Caption := Format('Saturation: %n',
    [FTrackSaturation.Position / 100.0]);
  FLabelGamma.Caption := Format('Gamma: %n',
    [FTrackGamma.Position / 100.0]);
end;

{ ======================= Video Filters (Tab 3) ========================== }

procedure TDemoForm.AnyFilterClick(Sender: TObject);
begin
  { the filter switches only remember their state - they become active
    on the next load or via the seamless reload button }
  if (FXFade = NIL) then Exit;
  FXFade.FilterBlur := FChkFilterBlur.Checked;
  FXFade.FilterSharpen := FChkFilterSharpen.Checked;
  FXFade.FilterSepia := FChkFilterSepia.Checked;
  FXFade.FilterEdge := FChkFilterEdge.Checked;
  FXFade.FilterGradient := FChkFilterGradient.Checked;
  FXFade.FilterNoise := FChkFilterNoise.Checked;
  FXFade.FilterPsychedelic := FChkFilterPsychedelic.Checked;
  FXFade.FilterPosterize := FChkFilterPosterize.Checked;
  FXFade.FilterPuzzle := FChkFilterPuzzle.Checked;
  FXFade.FilterWave := FChkFilterWave.Checked;
end;

procedure TDemoForm.BtnApplyFiltersClick(Sender: TObject);
begin
  if (FXFade = NIL) then Exit;
  AnyFilterClick(NIL);   { safely apply the filter states }
  FXFade.ReloadCurrentWithFilters;   { 150 ms seamless crossfade reload }
end;

{ ======================= Overlays (Tab 4) =============================== }

procedure TDemoForm.ChkLogoClick(Sender: TObject);
begin
  { logo without a new file: just toggles on/off with the last file }
  if (FXFade = NIL) then Exit;
  if FChkLogo.Checked and (FLogoFileName <> '') then
    FXFade.SetLogoOverlay(True, FLogoFileName, FTrackLogoX.Position,
      FTrackLogoY.Position, FTrackLogoOpacity.Position)
  else if (not FChkLogo.Checked) then
    FXFade.SetLogoOverlay(False, '', 0, 0, 0);
end;

procedure TDemoForm.BtnLogoLoadClick(Sender: TObject);
var
  SavedFilter: string;
  SavedTitle: string;
begin
  if (FXFade = NIL) then Exit;

  { temporarily switch the dialog filter to images - afterwards restore
    the media filter so "Add Files" stays untouched }
  SavedFilter := FOpenDialog.Filter;
  SavedTitle := FOpenDialog.Title;
  FOpenDialog.Filter := 'Images (*.png;*.jpg;*.bmp)|*.png;*.jpg;*.bmp';
  FOpenDialog.Title := 'Load logo image';
  try
    if FOpenDialog.Execute then
    begin
      FLogoFileName := FOpenDialog.FileName;
      FChkLogo.Checked := True;
      FXFade.SetLogoOverlay(True, FLogoFileName, FTrackLogoX.Position,
        FTrackLogoY.Position, FTrackLogoOpacity.Position);
    end;
  finally
    FOpenDialog.Filter := SavedFilter;
    FOpenDialog.Title := SavedTitle;
  end;
end;

procedure TDemoForm.LogoTrackChange(Sender: TObject);
begin
  { live update: follow position/opacity while the logo is active }
  if (FXFade <> NIL) and FChkLogo.Checked and (FLogoFileName <> '') then
    FXFade.SetLogoOverlay(True, FLogoFileName, FTrackLogoX.Position,
      FTrackLogoY.Position, FTrackLogoOpacity.Position);
end;

procedure TDemoForm.ChkMarqueeClick(Sender: TObject);
begin
  if (FXFade = NIL) then Exit;
  if FChkMarquee.Checked then
    FXFade.SetMarqueeOverlay(True, FEditMarquee.Text, 20, 20,
      FTrackMarqueeSize.Position, 255, $FFFFFF)
  else
    FXFade.SetMarqueeOverlay(False, '', 0, 0, 0, 0, 0);
end;

procedure TDemoForm.EditMarqueeChange(Sender: TObject);
begin
  if (FXFade <> NIL) and FChkMarquee.Checked then
    FXFade.SetMarqueeOverlay(True, FEditMarquee.Text, 20, 20,
      FTrackMarqueeSize.Position, 255, $FFFFFF);
end;

procedure TDemoForm.MarqueeSizeChange(Sender: TObject);
begin
  if (FXFade <> NIL) and FChkMarquee.Checked then
    FXFade.SetMarqueeOverlay(True, FEditMarquee.Text, 20, 20,
      FTrackMarqueeSize.Position, 255, $FFFFFF);
end;

{ ======================= Equalizer & Audio (Tab 5) ====================== }

procedure TDemoForm.ChkEqualizerClick(Sender: TObject);
begin
  if (FXFade <> NIL) then
    FXFade.EqualizerEnabled := FChkEqualizer.Checked;
end;

procedure TDemoForm.CmbEqPresetChange(Sender: TObject);
begin
  if (FXFade <> NIL) and (FCmbEqPreset.ItemIndex >= 0) then
    FXFade.ApplyEqualizerPreset(FCmbEqPreset.ItemIndex);
end;

procedure TDemoForm.EqBandChange(Sender: TObject);
var
  Band: Integer;
begin
  if (FXFade = NIL) then Exit;
  Band := (Sender as TTrackBar).Tag;
  if (Band >= 0) and (Band <= 9) then
    FXFade.SetEqualizerBand(Band, FEqBars[Band].Position);
end;

procedure TDemoForm.CmbAudioChannelChange(Sender: TObject);
begin
  if (FXFade = NIL) or (FCmbAudioChannel.ItemIndex < 0) then Exit;
  case FCmbAudioChannel.ItemIndex of
    0: FXFade.AudioChannelMode := acmStereo;
    1: FXFade.AudioChannelMode := acmMono;
    2: FXFade.AudioChannelMode := acmReverseStereo;
    3: FXFade.AudioChannelMode := acmLeft;
    4: FXFade.AudioChannelMode := acmRight;
    5: FXFade.AudioChannelMode := acmDolby;
  end;
end;

procedure TDemoForm.TrackAudioDelayChange(Sender: TObject);
begin
  if (FXFade <> NIL) then
    FXFade.AudioDelayMs := FTrackAudioDelay.Position;
end;

{ ======================= DVD/BD & Stream (Tab 6) ======================== }

procedure TDemoForm.NavButtonClick(Sender: TObject);
begin
  if (FXFade = NIL) then Exit;
  { action by button - libvlc_navigate_mode_t:
    0 = Activate, 1 = Up, 2 = Down, 3 = Left, 4 = Right }
  if (Sender = FBtnNavUp) then FXFade.NavigateMenu(1)
  else if (Sender = FBtnNavDown) then FXFade.NavigateMenu(2)
  else if (Sender = FBtnNavLeft) then FXFade.NavigateMenu(3)
  else if (Sender = FBtnNavRight) then FXFade.NavigateMenu(4)
  else if (Sender = FBtnNavOk) then FXFade.NavigateMenu(0)
  else if (Sender = FBtnNavMenu) then FXFade.NavigateMenu(5);
end;

procedure TDemoForm.BtnRefreshListsClick(Sender: TObject);
var
  Titles, Chapters, Audio, Subs: TStringList;
  I: Integer;
begin
  if (FXFade = NIL) then Exit;

  { fetch all lists in one go - order: titles, chapters (of the active
    title), audio tracks, subtitle tracks. Entry format: "Name" with
    Objects[i] = Id. }
  Titles := TStringList.Create;
  Chapters := TStringList.Create;
  Audio := TStringList.Create;
  Subs := TStringList.Create;
  try
    FXFade.GetTitles(Titles);
    if (FCmbTitles.Items.Count > 0) and (FCmbTitles.ItemIndex >= 0) then
      FXFade.GetChapters(Chapters)
    else if (Titles.Count > 0) then
      FXFade.GetChapters(Chapters);
    FXFade.GetAudioTracks(Audio);
    FXFade.GetSubtitleTracks(Subs);

    FCmbTitles.Items.BeginUpdate;
    FCmbTitles.Items.Clear;
    for I := 0 to Titles.Count - 1 do
      FCmbTitles.Items.AddObject(Titles[I], Titles.Objects[I]);
    FCmbTitles.Items.EndUpdate;

    FCmbChapters.Items.BeginUpdate;
    FCmbChapters.Items.Clear;
    for I := 0 to Chapters.Count - 1 do
      FCmbChapters.Items.AddObject(Chapters[I], Chapters.Objects[I]);
    FCmbChapters.Items.EndUpdate;

    FCmbAudioTracks.Items.BeginUpdate;
    FCmbAudioTracks.Items.Clear;
    for I := 0 to Audio.Count - 1 do
      FCmbAudioTracks.Items.AddObject(Audio[I], Audio.Objects[I]);
    FCmbAudioTracks.Items.EndUpdate;

    FCmbSubtitleTracks.Items.BeginUpdate;
    FCmbSubtitleTracks.Items.Clear;
    for I := 0 to Subs.Count - 1 do
      FCmbSubtitleTracks.Items.AddObject(Subs[I], Subs.Objects[I]);
    FCmbSubtitleTracks.Items.EndUpdate;
  finally
    Titles.Free;
    Chapters.Free;
    Audio.Free;
    Subs.Free;
  end;
end;

procedure TDemoForm.CmbTitlesChange(Sender: TObject);
var
  Id: Integer;
begin
  if (FXFade = NIL) or (FCmbTitles.ItemIndex < 0) then Exit;
  Id := Integer(FCmbTitles.Items.Objects[FCmbTitles.ItemIndex]);
  FXFade.SetTitle(Id);
end;

procedure TDemoForm.CmbChaptersChange(Sender: TObject);
var
  Id: Integer;
begin
  if (FXFade = NIL) or (FCmbChapters.ItemIndex < 0) then Exit;
  Id := Integer(FCmbChapters.Items.Objects[FCmbChapters.ItemIndex]);
  FXFade.SetChapter(Id);
end;

procedure TDemoForm.CmbAudioTracksChange(Sender: TObject);
var
  Id: Integer;
begin
  if (FXFade = NIL) or (FCmbAudioTracks.ItemIndex < 0) then Exit;
  Id := Integer(FCmbAudioTracks.Items.Objects[FCmbAudioTracks.ItemIndex]);
  FXFade.SetAudioTrack(Id);
end;

procedure TDemoForm.CmbSubtitleTracksChange(Sender: TObject);
var
  Id: Integer;
begin
  if (FXFade = NIL) or (FCmbSubtitleTracks.ItemIndex < 0) then Exit;
  Id := Integer(FCmbSubtitleTracks.Items.Objects[FCmbSubtitleTracks.ItemIndex]);
  FXFade.SetSubtitleTrack(Id);
end;

procedure TDemoForm.BtnLoadSrtClick(Sender: TObject);
begin
  if (FXFade = NIL) then Exit;
  if FOpenDialog.Execute then
    FXFade.LoadSubtitleFile(FOpenDialog.FileName);
end;

procedure TDemoForm.CacheEditExit(Sender: TObject);
begin
  if (FXFade = NIL) then Exit;
  FXFade.FileCachingMs := StrToIntDef(FEditFileCache.Text, 300);
  FXFade.NetworkCachingMs := StrToIntDef(FEditNetCache.Text, 1000);
end;

procedure TDemoForm.ChkRestreamClick(Sender: TObject);
begin
  if (FXFade = NIL) then Exit;
  FXFade.RestreamEnabled := FChkRestream.Checked;
  FXFade.RestreamUrl := Trim(FEditRestreamUrl.Text);
end;

procedure TDemoForm.EditRestreamUrlExit(Sender: TObject);
begin
  if (FXFade = NIL) then Exit;
  FXFade.RestreamUrl := Trim(FEditRestreamUrl.Text);
end;

procedure TDemoForm.ChkChromecastClick(Sender: TObject);
begin
  if (FXFade = NIL) then Exit;
  FXFade.ChromecastEnabled := FChkChromecast.Checked;
  FXFade.ChromecastIP := Trim(FEditChromecastIp.Text);
end;

procedure TDemoForm.EditChromecastIpExit(Sender: TObject);
begin
  if (FXFade = NIL) then Exit;
  FXFade.ChromecastIP := Trim(FEditChromecastIp.Text);
end;

{ ======================= drawing (offscreen bitmap) ==================== }

procedure TDemoForm.VisPanelPaintHandler(Sender: TObject);
var
  Bmp: TBitmap;
  Cnv: TCanvas;
  W, H, I, ColW: Integer;
  Peak, DrawH, MidY, Half: Integer;
  ScaledL, ScaledR: Double;
  SnapPeaks: array[0..VIS_COLUMNS - 1] of Integer;
  SnapL, SnapR, SnapCount: Integer;
  SnapRmsL, SnapRmsR: Int64;
begin
  if (FVisPanel = NIL) then Exit;
  W := FVisPanel.Width;
  H := FVisPanel.Height;
  if (W <= 0) or (H <= 0) then Exit;

  { --- copy the snapshot under lock (the mixer thread writes) --------- }
  EnterCriticalSection(FCritInitialized);
  try
    Move(FVisPeaks, SnapPeaks, SizeOf(SnapPeaks));
    SnapL := FVisLPeak;
    SnapR := FVisRPeak;
    SnapCount := FVisRmsCount;
    SnapRmsL := FVisRmsL;
    SnapRmsR := FVisRmsR;
    { for the next cycle: let the peaks decay gently
      (3/4 left = softer decay, roughly a 4-frame half-life) }
    for I := 0 to VIS_COLUMNS - 1 do
      FVisPeaks[I] := FVisPeaks[I] * 3 div 4;
    FVisLPeak := FVisLPeak * 3 div 4;
    FVisRPeak := FVisRPeak * 3 div 4;
    FVisRmsL := 0;
    FVisRmsR := 0;
    FVisRmsCount := 0;
  finally
    LeaveCriticalSection(FCritInitialized);
  end;

  { --- draw EVERYTHING into the offscreen bitmap first --------------- }
  { build it up completely first, then copy it to the visible canvas in
    ONE pass - no intermediate state flickers. }
  Bmp := TBitmap.Create;
  try
    Bmp.Width := W;
    Bmp.Height := H;
    Cnv := Bmp.Canvas;

    { background }
    Cnv.Brush.Color := clBlack;
    Cnv.Pen.Color := clBlack;
    Cnv.FillRect(Rect(0, 0, W, H));

    { center lines }
    MidY := H div 2;
    Half := H div 2 - 2;
    if Half < 1 then Half := 1;

    { waveform columns }
    ColW := (W + VIS_COLUMNS - 1) div VIS_COLUMNS;
    if ColW < 1 then ColW := 1;

    Cnv.Pen.Color := clLime;
    Cnv.MoveTo(0, MidY);
    Cnv.LineTo(W, MidY);

    Cnv.Brush.Color := clLime;
    for I := 0 to VIS_COLUMNS - 1 do
    begin
      if (I >= SnapCount) and (SnapCount = 0) then Break;
      Peak := SnapPeaks[I];
      if Peak <= 0 then Continue;
      { left half: only the L-channel peak, scaled to half the height }
      DrawH := (Peak * Half) div 32768;
      if DrawH < 1 then DrawH := 1;
      { column I left: deck waveform in the upper band }
      Cnv.FillRect(Rect(I * W div VIS_COLUMNS,
        MidY - DrawH,
        I * W div VIS_COLUMNS + ColW,
        MidY + 1));
    end;

    { level bars: peak L/R (green/yellow) }
    if (SnapCount > 0) then
    begin
      ScaledL := (SnapL / 32768.0) * (W / 2);
      if ScaledL > (W / 2) then ScaledL := W / 2;
      ScaledR := (SnapR / 32768.0) * (W / 2);
      if ScaledR > (W / 2) then ScaledR := W / 2;

      { L bar (green) }
      Cnv.Brush.Color := clGreen;
      Cnv.FillRect(Rect(W div 2 - Trunc(ScaledL), 4,
        W div 2, 10));
      { R bar (yellow) }
      Cnv.Brush.Color := clYellow;
      Cnv.FillRect(Rect(W div 2, 4,
        W div 2 + Trunc(ScaledR), 10));
    end;

    { --- transfer the complete bitmap in a single pass ------------------ }
    FVisPanel.Canvas.Draw(0, 0, Bmp);
  finally
    Bmp.Free;
  end;
end;

{ ======================= player events (VCL thread) ===================== }

procedure TDemoForm.HandleFadeOutDone(Sender: TObject; DeckIndex: Integer);
begin
  { fade-out ramp reached 0.0 - VLC is paused now }
  UpdateStatusLine;
end;

procedure TDemoForm.HandleFadeInDone(Sender: TObject; DeckIndex: Integer);
begin
  UpdateStatusLine;
end;

procedure TDemoForm.HandleCrossfadeDone(Sender: TObject; DeckIndex: Integer);
begin
  { deck switch completed - advance the old entry if needed }
  UpdateStatusLine;
end;

procedure TDemoForm.HandleDeckError(Sender: TObject; DeckIndex: Integer;
  Mrl: WideString);
begin
  FLabelStatus.Caption := Format(' Error deck %d: %s', [DeckIndex, Mrl]);
end;

{ ======================= status line ==================================== }

procedure TDemoForm.UpdateStatusLine;
var
  S: string;
begin
  if (FXFade = NIL) then
  begin
    FLabelStatus.Caption := ' Idle';
    Exit;
  end;
  S := Format(' Deck %s | Tracks: %d | Pos: %d | Zoom: %d %%',
    [chr(65 + FXFade.ActiveDeckIndex), FPlaylist.Count,
     FCurrentIndex + 1, Round(FXFade.ZoomScale * 100)]);
  case FXFade.State of
    xfsStopped    : S := S + ' | stopped';
    xfsPlaying    : S := S + ' | playing';
    xfsPausing    : S := S + ' | fade-out...';
    xfsPaused     : S := S + ' | paused (fade)';
    xfsCrossfading: S := S + ' | crossfading...';
  end;
  FLabelStatus.Caption := S;
end;

{ ======================= mouse on the video (zoom/pan) ================== }

{ drag panning: hold the left button and drag while zoomed. The deltas
  are clamped to video pixels via the zoom factor: at 2x zoom one
  screen pixel moves ~2 video pixels of the crop. Without zoom (100 %)
  nothing happens (no crop to move). }

procedure TDemoForm.PanelVideoMouseDown(Sender: TObject;
  Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
begin
  if (FXFade = NIL) then Exit;
  if (Button = mbLeft) then
  begin
    FDragging := True;
    FDragLastX := X;
    FDragLastY := Y;
  end
  else if (Button = mbMiddle) then
  begin
    { middle click = reset zoom }
    FXFade.ResetZoom;
    UpdateZoomLabel;
  end;
end;

procedure TDemoForm.PanelVideoMouseMove(Sender: TObject;
  Shift: TShiftState; X, Y: Integer);
var
  DeltaX, DeltaY: Integer;
begin
  if (not FDragging) or (FXFade = NIL) then Exit;
  if (FXFade.ZoomScale <= 1.0) then
  begin
    { no panning without zoom - just follow the drag anchor }
    FDragLastX := X;
    FDragLastY := Y;
    Exit;
  end;
  DeltaX := X - FDragLastX;
  DeltaY := Y - FDragLastY;
  if (DeltaX = 0) and (DeltaY = 0) then Exit;
  { container engine: panning in PARENT pixels - no ZoomScale pre-factor
    anymore (the scaling lives in the SetBounds of the panel,
    not in the deltas). }
  FXFade.PanZoom(DeltaX, DeltaY);
  FDragLastX := X;
  FDragLastY := Y;
end;

procedure TDemoForm.PanelVideoMouseUp(Sender: TObject;
  Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
begin
  if (Button = mbLeft) then
    FDragging := False;
end;

{ convert the screen mouse position into the video panel's local
  coordinates - only when the cursor is really over the panel. }
function TDemoForm.VideoLocalMouse(var LocalX, LocalY: Integer): Boolean;
var
  Pt: TPoint;
  Local: TPoint;
begin
  Result := False;
  if (FPanelVideo = NIL) then Exit;
  Pt := Mouse.CursorPos;
  Local := FPanelVideo.ScreenToClient(Pt);
  if not PtInRect(FPanelVideo.ClientRect, Local) then
    Exit;
  LocalX := Local.x;
  LocalY := Local.y;
  Result := True;
end;

{ mouse wheel zoom exactly at the cursor position (feature 1). Positive
  WheelDelta = zoom in, negative = zoom out; factor 1.25 per notch.
  TPasLibVlcPlayer on the deck filters mouse messages itself, so we
  react form-wide here and filter by position. }
procedure TDemoForm.WMMouseWheel(var Msg: TMessage);
var
  LocalX, LocalY: Integer;
  NewScale: Single;
begin
 { if (FXFade = NIL) then            //zoom at mouse pos not working like i want still
  begin
    inherited;
    Exit;
  end;
  if not VideoLocalMouse(LocalX, LocalY) then
  begin
    inherited;
    Exit;
  end;

  if (SmallInt(HiWord(Msg.WParam)) > 0) then
    NewScale := FXFade.ZoomScale * 1.25
  else
    NewScale := FXFade.ZoomScale / 1.25;
  if (NewScale < 1.0) then NewScale := 1.0;
  if (NewScale > 10.0) then NewScale := 10.0;

  FXFade.ZoomAtPoint(NewScale, LocalX, LocalY);
  UpdateZoomLabel;                                   }
  Msg.Result := 1;   { wheel handled - do not pass it on }
end;

{ ======================= Resize ========================================= }

procedure TDemoForm.FormCanResize(Sender: TObject; var NewWidth,
  NewHeight: Integer; var Resize: Boolean);
begin
  { minimum size so the playlist + tabs remain reasonably usable. The
    actual layout is done by the align properties: alBottom (290 px at
    the bottom), alLeft (280 px playlist), alClient (video fills
    everything). When maximizing ONLY the video grows - as required. }
  Resize := (NewWidth >= 700) and (NewHeight >= 520);
end;

end.

unit uFrameBridgeReader;
{
  ============================================================================
  uFrameBridgeReader.pas - Shared-Memory Video/Audio Frame-Reader
  ---------------------------------------------------------------------------
  Reads the shared-memory frame bridge "Local\PasLibVlcFrameBridge"
  maintained by TPasLibVlcCrossfadePlayer (FrameBridgeEnabled = True):

    Layout: [record identical to TFrameBridgeHeader] [RGBA32 pixels]
    Magic $564C4346 ('VLCF'), FrameCounter incremented atomically,
    Width/Height/Stride, AudioPeakL/R (0..1).

  Intended as a bridge to GPU effect engines such as C.H.A.O.S. or
  "Alive Particles": each frame pulls a snapshot COPY of the pixel data
  (the mixer thread keeps writing in parallel), the peaks provide the
  audio reactivity. No VLC, no player dependency - Windows API only.
  Delphi 7..13, Win32 + Win64.

  Usage (e.g. a particle engine):
    Reader := TFrameBridgeReader.Create;
    Reader.Open('Local\PasLibVlcFrameBridge');
    ...
    if Reader.PollFrame then          { True = new frame since the last poll }
    begin
      Reader.Bits^                    { RGBA32, Reader.Width*Reader.Height }
      Reader.PeakL / Reader.PeakR     { 0..1 audio level }
    end;
  ============================================================================
}

interface

uses
  Windows, Classes, SysUtils;

const
  { must stay identical to the header on the writer side
    (PasLibVlcCrossfadePlayer.pas). 28 bytes packed. }
  FRAME_BRIDGE_MAGIC = $564C4346;      { 'VLCF' }

type
  { layout identical to TFrameBridgeHeader in the player (packed, 28
    bytes): Magic, FrameCounter (atomically incremented), Width/Height/
    Stride, AudioPeakL/R, followed by Width*Height*4 RGBA32 bytes. }
  PFrameBridgeReaderHeader = ^TFrameBridgeReaderHeader;
  TFrameBridgeReaderHeader = packed record
    Magic        : Cardinal;   { $564C4346 = 'VLCF' }
    FrameCounter : Cardinal;   { atomically incremented by the player }
    Width        : Integer;    { pixels }
    Height       : Integer;    { pixels }
    Stride       : Integer;    { bytes per row (pitch) }
    AudioPeakL   : Single;     { 0..1, left level }
    AudioPeakR   : Single;     { 0..1, right level }
  end;

  { read-only access to the frame bridge. No ownership of the data -
    OpenFileMapping(FILE_MAP_READ) is enough; the writer side is the
    player. All reads are deliberately tolerant of format changes
    (the width can change on reload) and of a missing bridge. }
  TFrameBridgeReader = class(TObject)
  private
    FMapHandle    : THandle;     { OpenFileMapping handle }
    FBase         : Pointer;     { MapViewOfFile base (read-only) }
    FLastCounter  : Cardinal;    { last seen frame counter }
    FSnapshot     : PByte;       { internal copy of the pixel data }
    FSnapshotSize : DWORD;       { bytes used in the snapshot }
    FSnapshotCap  : DWORD;       { bytes reserved in the snapshot }
    FWidth        : Integer;     { width of the last snapshot }
    FHeight       : Integer;     { height of the last snapshot }
    FStride       : Integer;     { pitch of the last snapshot }
    FPeakL        : Single;
    FPeakR        : Single;
    FErrorMessage : string;
    function  GetHeader: PFrameBridgeReaderHeader;
    function  EnsureSnapshot(ANeeded: DWORD): Boolean;
  public
    constructor Create;
    destructor  Destroy; override;

    { open the bridge under its name (read-only). Returns True on
      success. If it does not exist yet (player not running / bridge
      off), NO error is raised - PollFrame/Open can be called again
      later (try-open pattern for GPU engines). }
    function  Open(const AName: string): Boolean;
    { close the bridge (UnmapViewOfFile + CloseHandle). }
    procedure Close;
    { True when the bridge is open and the header is valid. }
    function  IsOpen: Boolean;

    { read one frame: True = NEW frame since the last call
      (the FrameCounter has changed). Also pulls a consistent snapshot
      COPY of the pixel data (the player keeps writing in parallel -
      the snapshot protects the reading side from tearing). Returns
      False for an old frame or a missing/invalid bridge. }
    function  PollFrame: Boolean;

    { last snapshot: RGBA32 bytes (Width*Height*4), row by row with
      Stride bytes each (if the player-side pitch > Width*4).
      valid only after PollFrame = True. }
    property Bits: PByte read FSnapshot;
    property Width: Integer read FWidth;
    property Height: Integer read FHeight;
    property Stride: Integer read FStride;
    { audio level 0..1 of the last frame (live from the SHM). }
    property PeakL: Single read FPeakL;
    property PeakR: Single read FPeakR;
    { last error text ('' = none). }
    property ErrorMessage: string read FErrorMessage;
  end;

implementation

{ ======================= TFrameBridgeReader ============================== }

constructor TFrameBridgeReader.Create;
begin
  inherited Create;
  FMapHandle := 0;
  FBase := NIL;
  FSnapshot := NIL;
  FSnapshotSize := 0;
  FSnapshotCap := 0;
  FLastCounter := 0;
  FWidth := 0;
  FHeight := 0;
  FStride := 0;
  FPeakL := 0.0;
  FPeakR := 0.0;
  FErrorMessage := '';
end;

destructor TFrameBridgeReader.Destroy;
begin
  Close;
  if (FSnapshot <> NIL) then
  begin
    FreeMem(FSnapshot);
    FSnapshot := NIL;
  end;
  FSnapshotCap := 0;
  FSnapshotSize := 0;
  inherited Destroy;
end;

function TFrameBridgeReader.GetHeader: PFrameBridgeReaderHeader;
begin
  if (FBase = NIL) then
    Result := NIL
  else
    Result := PFrameBridgeReaderHeader(FBase);
end;

function TFrameBridgeReader.EnsureSnapshot(ANeeded: DWORD): Boolean;
var
  NewCap: DWORD;
begin
  Result := False;
  if (ANeeded = 0) then Exit;
  if (FSnapshotCap >= ANeeded) then
  begin
    Result := True;
    Exit;
  end;
  { allocate capacity in 64 KB steps so that rare re-allocations
    (format changes) do not disturb the timing }
  NewCap := ((ANeeded + $FFFF) and DWORD(not $FFFF));
  if (FSnapshot = NIL) then
    GetMem(FSnapshot, NewCap)
  else
  begin
    { D7-compatible: reallocate + copy (ReallocMem exists in D7 -
      we use it directly) }
    ReallocMem(FSnapshot, NewCap);
  end;
  FSnapshotCap := NewCap;
  Result := (FSnapshot <> NIL);
end;

function TFrameBridgeReader.Open(const AName: string): Boolean;
var
  AnsiName: AnsiString;
begin
  Result := False;
  FErrorMessage := '';

  if IsOpen then
    Close;   { idempotent: a repeated Open closes first }

  AnsiName := AnsiString(AName);
  FMapHandle := OpenFileMapping(FILE_MAP_READ, False,
    PChar(AnsiName));
  if (FMapHandle = 0) then
  begin
    FErrorMessage := Format(
      'OpenFileMapping("%s") failed (bridge not active yet?)',
      [AName]);
    Exit;   { not a hard error - try again later }
  end;

  FBase := MapViewOfFile(FMapHandle, FILE_MAP_READ, 0, 0, 0);
  if (FBase = NIL) then
  begin
    FErrorMessage := 'MapViewOfFile failed';
    CloseHandle(FMapHandle);
    FMapHandle := 0;
    Exit;
  end;

  { check the magic - if the block is not (or no longer) owned by our
    player, we silently refuse to read }
  if (GetHeader().Magic <> FRAME_BRIDGE_MAGIC) then
  begin
    FErrorMessage := Format('wrong magic: $%08X (expected $%08X)',
      [GetHeader().Magic, FRAME_BRIDGE_MAGIC]);
    Close;
    Exit;
  end;

  FLastCounter := GetHeader.FrameCounter;
  Result := True;
end;

procedure TFrameBridgeReader.Close;
begin
  if (FBase <> NIL) then
  begin
    UnmapViewOfFile(FBase);
    FBase := NIL;
  end;
  if (FMapHandle <> 0) then
  begin
    CloseHandle(FMapHandle);
    FMapHandle := 0;
  end;
  FWidth := 0;
  FHeight := 0;
  FStride := 0;
end;

function TFrameBridgeReader.IsOpen: Boolean;
begin
  Result := (FBase <> NIL) and (FMapHandle <> 0) and
    (GetHeader() <> NIL) and (GetHeader().Magic = FRAME_BRIDGE_MAGIC);
end;

function TFrameBridgeReader.PollFrame: Boolean;
var
  Hdr: PFrameBridgeReaderHeader;
  DataSize: DWORD;
  SrcBase: PByte;
begin
  Result := False;
  if not IsOpen then
  begin
    FErrorMessage := 'PollFrame without an open bridge';
    Exit;
  end;

  Hdr := GetHeader;
  if (Hdr = NIL) then Exit;

  { new frame? FrameCounter is incremented atomically on the writer side }
  if (Hdr^.FrameCounter = FLastCounter) then
    Exit;   { still the old state }
  FLastCounter := Hdr^.FrameCounter;

  { valid format? }
  if (Hdr^.Width <= 0) or (Hdr^.Height <= 0) or (Hdr^.Stride <= 0) then
  begin
    FErrorMessage := Format('invalid format %dx%d stride %d',
      [Hdr^.Width, Hdr^.Height, Hdr^.Stride]);
    Exit;
  end;

  { copy the pixel data behind the header: the complete block including
    possible per-row padding (stride-sized). The snapshot grows on
    demand (ReallocMem in 64 KB steps). }
  DataSize := DWORD(Hdr^.Stride) * DWORD(Hdr^.Height);
  if not EnsureSnapshot(DataSize) then
  begin
    FErrorMessage := 'snapshot allocation failed';
    Exit;
  end;

  { copy: the base is the start of the SHM, the pixels follow the header }
  SrcBase := PByte(DWORD_PTR(FBase) + SizeOf(TFrameBridgeReaderHeader));
  Move(SrcBase^, FSnapshot^, DataSize);

  { take over metadata + peaks }
  FWidth := Hdr^.Width;
  FHeight := Hdr^.Height;
  FStride := Hdr^.Stride;
  FPeakL := Hdr^.AudioPeakL;
  FPeakR := Hdr^.AudioPeakR;
  FSnapshotSize := DataSize;
  FErrorMessage := '';
  Result := True;
end;

end.

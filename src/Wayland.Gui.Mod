MODULE Gui;  (*Wayland version for Linux*)

IMPORT SYSTEM, H := Host, Files, Texts;

CONST
  Width*              = 1536;
  Height*             = 1152;
  Stride*             = Width DIV 8;  (*Oberon single bit per pixel bitmap stride*)
  ShmPoolSize         = Width * Height * 4;
  KeyBufSize          = 16;
  ReceiveBufferLength = 4096;
  BitReverse*         = FALSE;
  Foreground          = 0D0D0D0H;  (*0FFFFFFH;*)
  Background          = 0101010H;  (*0;*)


VAR

  Socket:     INTEGER;

  SendBuffer: ARRAY 2048 OF BYTE;
  SendOut:    INTEGER;
  SendHeader: INTEGER;

  ReceiveBuffer: ARRAY ReceiveBufferLength OF BYTE;
  ReceiveLen:    INTEGER;  (*extent of data loaded in receive buffer*)
  EventOut:      INTEGER;  (*offset of start of current event in receive buffer*)
  EventId:       INTEGER;  (*current Event header content*)
  EventOp:       INTEGER;
  EventSize:     INTEGER;
  ReceiveOut:    INTEGER;  (*offset of next data to read from event*)

  ShmFd:         INTEGER;  (*shared memory*)
  ShmPoolData:   INTEGER;

  LatestId:      INTEGER;
  Display:       INTEGER;
  WlRegistry:    INTEGER;
  WlShm:         INTEGER;
  WlShmPool:     INTEGER;
  WlBuffer:      INTEGER;
  XdgWmBase:     INTEGER;
  XdgToplevel:   INTEGER;
  XdgSurface:    INTEGER;
  WlSurface:     INTEGER;
  WlCompositor:  INTEGER;
  WlSeat:        INTEGER;
  WlOutput:      INTEGER;
  WlPointer:     INTEGER;
  WlKeyboard:    INTEGER;
  FrameCallback: INTEGER;

  (*Wayland state*)
  Serial:            INTEGER;  (*input event serial for move*)
  SurfaceConfigured: BOOLEAN;
  FrameRequested:    BOOLEAN;
  CloseRequested:    BOOLEAN;

  (*Oberon state*)
  MouseX:       INTEGER;
  MouseY:       INTEGER;
  MouseKeys:    SET;
  Keys:         ARRAY KeyBufSize OF BYTE;  (* Scancodes *)
  KeyFull:      BOOLEAN;
  KeyIn:        INTEGER;
  KeyOut:       INTEGER;

  KCtoScan:     INTEGER;  (* Address of table, index in [8..255] *)

  Dirtybottom:  INTEGER;  (* aka y      -  y increases from bottom to top *)
  Dirtytop:     INTEGER;  (* aka y + h  -  y increases from bottom to top *)

  Shutdown*:    BOOLEAN;

  Bits:         ARRAY Width * Height DIV 8 OF BYTE;

  BitmapAddress*: INTEGER;


PROCEDURE #0   sysread        (fd,     adr,     len:      INTEGER): INTEGER;
PROCEDURE #1   syswrite       (fd,     adr,     len:      INTEGER): INTEGER;
PROCEDURE #2   sysopen        (name,   flags,   mode:     INTEGER): INTEGER;
PROCEDURE #7   syspoll        (fds,    nfds,    timeout:  INTEGER): INTEGER;
PROCEDURE #9   sysmmap        (adr,    len,     prot, flags, file, offset: INTEGER): INTEGER;
PROCEDURE #16  sysioctl       (fd,     cmd,     arg:      INTEGER): INTEGER;
PROCEDURE #41  syssocket      (domain, type,    protocol: INTEGER): INTEGER;
PROCEDURE #46  syssendmsg     (fd,     msg,     flags:    INTEGER): INTEGER;
PROCEDURE #42  sysconnect     (fd,     sockadr, socklen:  INTEGER): INTEGER;
PROCEDURE #77  sysftruncate   (fd,     length:            INTEGER): INTEGER;
PROCEDURE #87  sysunlink      (name:                      INTEGER): INTEGER;
PROCEDURE #228 sysclockgettime(id,     adr:               INTEGER): INTEGER;


(* -------------------------------- Logging --------------------------------- *)

(*
PROCEDURE wn; BEGIN Texts.WriteLn(W); Texts.Append(Texts.Log, W.buf) END wn;
PROCEDURE wc (c: CHAR);          BEGIN Texts.Write(W, c)           END wc;
PROCEDURE ws (s: ARRAY OF CHAR); BEGIN Texts.WriteString(W, s)     END ws;
PROCEDURE wsn(s: ARRAY OF CHAR); BEGIN Texts.WriteString(W, s); wn END wsn;
PROCEDURE wh (i: INTEGER);       BEGIN Texts.WriteHex(W, i)        END wh;
PROCEDURE wi (i: INTEGER);       BEGIN Texts.WriteInt(W, i, 1)     END wi;
PROCEDURE wir(i, n: INTEGER);    BEGIN Texts.WriteInt(W, i, n)     END wir;
*)

PROCEDURE wn;                          BEGIN H.wn            END wn;
PROCEDURE wc (c: CHAR);                BEGIN H.wc(c)         END wc;
PROCEDURE ws (s: ARRAY OF CHAR);       BEGIN H.ws(s)         END ws;
PROCEDURE wsn(s: ARRAY OF CHAR);       BEGIN H.wsn(s)        END wsn;
PROCEDURE wi (i: INTEGER);             BEGIN H.wi(i)         END wi;
PROCEDURE wir(i, w: INTEGER; c: CHAR); BEGIN H.wir(i, w, c)  END wir;
PROCEDURE wh (i: INTEGER);             BEGIN H.wh(i)         END wh;
PROCEDURE whr(i, w: INTEGER; c: CHAR); BEGIN H.whr(i, w, c)  END whr;
PROCEDURE Fail(msg: ARRAY OF CHAR);    BEGIN H.Trap(0, msg)  END Fail;


(* ---------------------- Environment variable access ----------------------- *)

PROCEDURE ParseEnvVar(adr: INTEGER; VAR key, value: ARRAY OF CHAR);
VAR ks, ke, vs, ve, e: INTEGER;  ch: CHAR;
BEGIN key[0] := 0X;  value[0] := 0X;
  IF adr # 0 THEN
    SYSTEM.GET(adr, ch);
    ks := 0;  WHILE ch = " " DO INC(ks); SYSTEM.GET(adr+ks, ch) END;
    vs := ks;  WHILE (ch # "=") & (ch # 0X) DO
      IF ch # " " THEN ke := vs END;  INC(vs);  SYSTEM.GET(adr+vs, ch)
    END;
    IF ch = "=" THEN
      INC(vs);  SYSTEM.GET(adr+vs, ch);
      WHILE ch = " " DO INC(vs); SYSTEM.GET(adr+vs, ch) END;
      e := vs;  WHILE ch # 0X DO
        IF ch # " " THEN ve := e END;  INC(e);  SYSTEM.GET(adr+e, ch)
      END;
      IF (ke > ks) & (ve > vs) & (ke-ks+2 < LEN(key)) & (ve-vs+2 < LEN(value)) THEN
        SYSTEM.COPY(adr+ks, SYSTEM.ADR(key),   ke-ks+1);  key  [ke-ks+1] := 0X;
        SYSTEM.COPY(adr+vs, SYSTEM.ADR(value), ve-vs+1);  value[ve-vs+1] := 0X;
      END
    END
    (*H.ws("Parsed env var '"); H.ws(key); H.ws("' = '"); H.ws(value); H.wsn("'.")*)
  END
END ParseEnvVar;

PROCEDURE GetEnvVar(name: ARRAY OF CHAR; VAR value: ARRAY OF CHAR): BOOLEAN;
VAR
  env, varadr: INTEGER;
  key:         ARRAY 260 OF CHAR;
  found:       BOOLEAN;
BEGIN
  found := FALSE;  env := H.Environment;  SYSTEM.GET(env, varadr);
  WHILE (varadr # 0) & ~found DO
    ParseEnvVar(varadr, key, value);
    found := key = name;
    INC(env, 8);  SYSTEM.GET(env, varadr);
  END;
  IF ~found THEN value[0] := 0X END
RETURN found END GetEnvVar;


(* ----------------------- Wayland socket connection ------------------------ *)

PROCEDURE Connect;
CONST
  AFUNIX     = 1;
  SOCKSTREAM = 1;
VAR
  path: ARRAY 260  OF CHAR;
  disp: ARRAY 260  OF CHAR;
  addr: ARRAY 200 OF BYTE;  (*struct sockaddr_un*)
  len:  INTEGER;
  rv:   INTEGER;
BEGIN
  IF ~GetEnvVar("XDG_RUNTIME_DIR", path) THEN Fail("Couldn't get wayland directory from environment.") END;
  IF ~GetEnvVar("WAYLAND_DISPLAY", disp) THEN disp := "wayland-0" END;
  H.Append("/", path);
  H.Append(disp, path);
(*ws("Connecting to '");  ws(path);  wsn("'.");*)

  Socket := syssocket(AFUNIX, SOCKSTREAM, 0);  ASSERT(Socket >= 0);

  SYSTEM.PUT(SYSTEM.ADR(addr), SYSTEM.VAL(SYSTEM.INT16, AFUNIX));
  len := H.Length(path);  ASSERT(len + 2 <= LEN(addr));
  SYSTEM.COPY(SYSTEM.ADR(path), SYSTEM.ADR(addr[2]), len);
  rv := sysconnect(Socket, SYSTEM.ADR(addr), len + 2);  ASSERT(rv = 0);
END Connect;


(* ------------------------ Buffered request sending ------------------------ *)

PROCEDURE SendUnbuffered(buf: ARRAY OF BYTE; offset, len: INTEGER);
VAR rv: INTEGER;
BEGIN  ASSERT(offset + len <= LEN(buf));
  IF len > 0 THEN
    rv := syswrite(Socket, SYSTEM.ADR(buf) + offset, len);
    IF    rv < 0       THEN H.Trap(-1, "Write to Wayland server failed.")
    ELSIF rv < SendOut THEN H.Trap(-1, "Incomplete write to Wayland server.")
    END
  END
END SendUnbuffered;


PROCEDURE SetHeaderSize;
VAR size: SYSTEM.CARD16;
BEGIN
  IF SendOut > SendHeader THEN
    size := SendOut - SendHeader;
    SYSTEM.PUT(SYSTEM.ADR(SendBuffer[SendHeader]) + 6, size);
  END;
  SendHeader := SendOut
END SetHeaderSize;


PROCEDURE SendFlush;
BEGIN
  SetHeaderSize;
  IF SendOut > 0 THEN
    SendUnbuffered(SendBuffer, 0, SendOut);
    SendOut := 0;  SendHeader := 0;
  END
END SendFlush;

PROCEDURE SendBuf(buf: ARRAY OF BYTE; offset, len: INTEGER);
BEGIN
  IF len > 0 THEN
    IF SendOut + len > LEN(SendBuffer) THEN
      SendUnbuffered(SendBuffer, 0, SendHeader);  (*send all complete requests*)
      IF SendOut > SendHeader THEN  (*move incomplete request to start of buffer*)
        SYSTEM.COPY(SYSTEM.ADR(SendBuffer[SendHeader]),
                    SYSTEM.ADR(SendBuffer),
                    SendOut - SendHeader);
        DEC(SendOut, SendHeader);
      ELSE
        SendOut := 0
      END;
      SendHeader := 0;
      ASSERT(SendOut + len <= LEN(SendBuffer));
    END;

    SYSTEM.COPY(SYSTEM.ADR(buf[offset]), SYSTEM.ADR(SendBuffer[SendOut]), len);
    INC(SendOut, len)
  END
END SendBuf;

PROCEDURE Send(buf: ARRAY OF BYTE); BEGIN SendBuf(buf, 0, LEN(buf)) END Send;

PROCEDURE R16(i: INTEGER); BEGIN SendBuf(i, 0, 2) END R16;
PROCEDURE R32(i: INTEGER); BEGIN SendBuf(i, 0, 4) END R32;

PROCEDURE RString(str: ARRAY OF CHAR);
VAR
  u32: SYSTEM.CARD32;
  i:   INTEGER;
  len: INTEGER;
BEGIN
  len := H.Length(str)+1;  (*including zero terminator*)
  R32(len);
  WHILE i < len DO
    SYSTEM.GET(SYSTEM.ADR(str[i]), u32);  R32(u32);  INC(i, 4)
  END
END RString;


PROCEDURE wid(id: INTEGER);
BEGIN
  IF    id = Display       THEN ws("Display")
  ELSIF id = WlRegistry    THEN ws("WlRegistry")
  ELSIF id = WlShm         THEN ws("WlShm")
  ELSIF id = WlShmPool     THEN ws("WlShmPool")
  ELSIF id = WlBuffer      THEN ws("WlBuffer")
  ELSIF id = XdgWmBase     THEN ws("XdgWmBase")
  ELSIF id = XdgToplevel   THEN ws("XdgToplevel")
  ELSIF id = XdgSurface    THEN ws("XdgSurface")
  ELSIF id = WlSurface     THEN ws("WlSurface")
  ELSIF id = WlCompositor  THEN ws("WlCompositor")
  ELSIF id = WlSeat        THEN ws("WlSeat")
  ELSIF id = WlOutput      THEN ws("WlOutput")
  ELSIF id = WlPointer     THEN ws("WlPointer")
  ELSIF id = WlKeyboard    THEN ws("WlKeyboard")
  ELSIF id = FrameCallback THEN ws("FrameCallback")
  END
END wid;


PROCEDURE RHeader(id, opcode: INTEGER);
BEGIN
  SetHeaderSize;  (*fix size of previous header, if any*)
  R32(id);  R16(opcode);
  R16(0);  (*size filled later by SetHeaderSize above*)

  (*
  IF    (id = WlSurface)  & (opcode = 1) THEN wsn("* req surface attach *")
  ELSIF (id = WlSurface)  & (opcode = 3) THEN wsn("* req surface frame *")
  ELSIF (id = WlSurface)  & (opcode = 6) THEN wsn("* req surface commit *")
  ELSIF (id = WlSurface)  & (opcode = 9) THEN wsn("* req surface damage *")
  ELSIF (id = XdgSurface) & (opcode = 4) THEN wsn("* req xdgsurface ack configure *")
  ELSIF (id = XdgWmBase)  & (opcode = 3) THEN wsn("* req xdgwmbase pong *")
  ELSIF (id = WlRegistry) & (opcode = 0) THEN wsn("* req wlregistry bind *");
  ELSE ws("* req ");  wid(id);  ws(" ");  wi(opcode);  wsn(" *");
  END
  *)
END RHeader;


(* ------------------------ Buffered event reception ------------------------ *)

PROCEDURE GetU16(): INTEGER;
VAR u16: SYSTEM.CARD16;
BEGIN SYSTEM.GET(SYSTEM.ADR(ReceiveBuffer[ReceiveOut]), u16); INC(ReceiveOut, 2);
RETURN u16 END GetU16;

PROCEDURE GetU32(): INTEGER;
VAR u32: SYSTEM.CARD32;
BEGIN SYSTEM.GET(SYSTEM.ADR(ReceiveBuffer[ReceiveOut]), u32); INC(ReceiveOut, 4);
RETURN u32 END GetU32;

PROCEDURE GetString(VAR str: ARRAY OF CHAR);
VAR
  i:   INTEGER;
  len: INTEGER;
  u32: SYSTEM.CARD32;
BEGIN
  ASSERT(LEN(str) MOD 4 = 0);  (*we copy string content 4 bytes at a time*)
  len := GetU32();
  IF len > LEN(str) THEN Fail("Event string longer than buffer.") END;
  i := 0;
  WHILE i < len DO
    u32 := GetU32();
    SYSTEM.PUT(SYSTEM.ADR(str[i]), u32);
    INC(i, 4)
  END
END GetString;


PROCEDURE LoadReceiveBuffer;
VAR rv: INTEGER;
BEGIN
  SendFlush;

  (*Receive data into buffer retaining any data between EventOut and ReceiveLen*)
  IF EventOut < ReceiveLen THEN
    DEC(ReceiveLen, EventOut);
    SYSTEM.COPY(SYSTEM.ADR(ReceiveBuffer[EventOut]), SYSTEM.ADR(ReceiveBuffer), ReceiveLen);
  ELSE
    ReceiveLen := 0
  END;

  rv := sysread(Socket, SYSTEM.ADR(ReceiveBuffer[ReceiveLen]), ReceiveBufferLength-ReceiveLen);
  IF rv <= 0 THEN
    Fail("Could not read from Wayland socket.");
  ELSE
    INC(ReceiveLen, rv)
  END;

  IF ReceiveLen < 8 THEN Fail("Read incomplete header from Wayland socket.") END;

  EventOut   := 0;
  ReceiveOut := 0;
  EventId    := GetU32();
  EventOp    := GetU16();
  EventSize  := GetU16();

  IF EventSize > ReceiveLen THEN Fail("Read incomplete eventr from Wayland socket.") END;
END LoadReceiveBuffer;


PROCEDURE NextWaylandEvent;  (*Position buffer to next event, reloading if necessary*)
BEGIN
  ASSERT(   (ReceiveLen = 0)  &  (EventOut = 0)  &  (EventSize = 0)      (*initially*)
         OR (EventSize >= 8)  &  (EventOut + EventSize <= ReceiveLen));  (*complete event present*)

  IF EventOut + EventSize # ReceiveOut THEN
    ws("** Event ");  wi(EventId);  wsn(" incompletely processed.")
  END;

  INC(EventOut, EventSize);  (*Advance over current event (if any)*)

  IF EventOut + 8 > ReceiveLen THEN LoadReceiveBuffer
  ELSE
    ReceiveOut := EventOut;
    EventId    := GetU32();
    EventOp    := GetU16();
    EventSize  := GetU16();
    IF EventOut + EventSize > ReceiveLen THEN LoadReceiveBuffer END
  END;

  (*
  IF EventId = FrameCallback THEN wsn("* evt frame callback *")
  ELSE ws("* evt ");  wid(EventId);  ws(" ");  wi(EventOp);  wsn(" *");
  END
  *)
END NextWaylandEvent;


PROCEDURE NextWaylandEventReady(): BOOLEAN;
CONST
  FIONREAD = 541BH;  (*asm-generic/ioctls.h: #define FIONREAD 0x541B*)
VAR
  ready: BOOLEAN;
  count: SYSTEM.INT32;
BEGIN
  ready := EventOut + EventSize < ReceiveLen;
  IF ~ready THEN
    SendFlush;
    IF sysioctl(Socket, FIONREAD, SYSTEM.ADR(count)) < 0 THEN
      Fail("Could not get pending ready byte count on Wayland socket.");
    END;
    ready := count > 0
  END
RETURN ready END NextWaylandEventReady;


(* ----------------------------- Shared memory ------------------------------ *)

PROCEDURE CreateSharedMemoryFile;
CONST
  ORDWR     = 00000002H;  (*1<<1*)
  OCREAT    = 00000040H;  (*1<<6*)
  OEXCL     = 00000080H;  (*1<<7*)
  ONONBLOCK = 00000800H;  (*1<<11*)
  ONOFOLLOW = 00020000H;  (*1<<17*)
  OCLOEXEC  = 00080000H;  (*1<<19*)
  PROTREAD  = 1;
  PROTWRITE = 2;
  MAPSHARED = 1;
  EEXIST    = -17;
  fflags = ORDWR + OEXCL + OCREAT + ONOFOLLOW + OCLOEXEC + ONONBLOCK;
VAR
  tv:    RECORD- sec, nsec: INTEGER END;
  fname: ARRAY 100 OF CHAR;
  num:   ARRAY 25 OF CHAR;
  fd:    INTEGER;
  mem:   INTEGER;  (*memory address*)
  i:     INTEGER;
BEGIN
  (* Create shared memory file handle under /dev/shm *)
  ASSERT(sysclockgettime(0, SYSTEM.ADR(tv)) = 0);

  (*wsn("CreateSharedMemoryFile 1.");*)

  fname := "/dev/shm/wayland-test-";
  REPEAT
    H.IntToHex(tv.sec,  num);  H.Append(num, fname);
    H.IntToHex(tv.nsec, num);  H.Append(num, fname);
    (*ws("Shared memory name '");  ws(fname);  wsn("'.");*)
    fd := sysopen(SYSTEM.ADR(fname), fflags, 6 * 64);  (*6*64 = 600 octal*)
    INC(tv.nsec);
  UNTIL fd # EEXIST;
  IF fd < 0 THEN Fail("Could not create shared memory file.") END;
  ASSERT(sysunlink(SYSTEM.ADR(fname)) = 0);

  (*Set size and map to memory*)
  (*ws("Setting shared memory file size ");  wh(ShmPoolSize);  wsn("H.");*)
  ASSERT(sysftruncate(fd, ShmPoolSize) >= 0);
  mem := sysmmap(0, ShmPoolSize, PROTREAD+PROTWRITE, MAPSHARED, fd, 0);
  IF mem < 0 THEN Fail("Could not map shared memory.") END;

  (*Clear shared memory*)
  ASSERT(ShmPoolSize MOD 8 = 0);
  i := 0;  WHILE i < ShmPoolSize DO SYSTEM.PUT(mem+i, 0);  INC(i, 8) END;

  ShmFd       := fd;
  ShmPoolData := mem;
END CreateSharedMemoryFile;


(* ----------------------------- Event handling ----------------------------- *)

PROCEDURE AllocId(): INTEGER;
BEGIN INC(LatestId);  RETURN LatestId END AllocId;

PROCEDURE SkipEvent;
BEGIN ReceiveOut := EventOut + EventSize END SkipEvent;

PROCEDURE UnhandledEvent;
BEGIN
  ws("Unhandled event id ");  wid(EventId);  ws(", opcode ");  wi(EventOp);  wsn(".");
  SkipEvent
END UnhandledEvent;

PROCEDURE wfix(f: INTEGER);
BEGIN wi(f DIV 256);  wc(".");  wir(f MOD 256 * 1000 DIV 256, 3, "0") END wfix;


PROCEDURE HandleOutputEvent;
VAR scale, flags, width, height, refresh: INTEGER;
BEGIN
  ws("WlOutput event");
  IF    EventOp = 0 (*geometry*)     THEN ws(" geometry");     SkipEvent
  ELSIF EventOp = 1 (*mode*)         THEN ws(" mode");
                                          flags  := GetU32();  width   := GetU32();
                                          height := GetU32();  refresh := GetU32();
                                          ws(", flags ");    wi(flags);
                                          ws(", width ");    wi(width);
                                          ws(", height ");   wi(height);
                                          ws(", refresh ");  wi(refresh);
  ELSIF EventOp = 2 (*done*)         THEN ws(" done");         SkipEvent
  ELSIF EventOp = 3 (*scale*)        THEN ws(" scale ");
                                          scale := GetU32();  wi(scale)
  ELSIF EventOp = 4 (*name*)         THEN ws(" name");         SkipEvent
  ELSIF EventOp = 5 (*description*)  THEN ws(" description");  SkipEvent
  ELSIF EventOp = 6 (*subpixel*)     THEN ws(" subpixel");     SkipEvent
  ELSIF EventOp = 7 (*transform*)    THEN ws(" transform");    SkipEvent
  ELSIF EventOp = 8 (*bitfieldmode*) THEN ws(" bitfieldmode"); SkipEvent
  ELSE SkipEvent
  END;
  wsn(".");
END HandleOutputEvent;


PROCEDURE HandleSurfaceEvent;
VAR output, scale, transform: INTEGER;
BEGIN
  ws("WlSurface event");
  IF    EventOp = 0 (*enter*)                      THEN
    ws(" enter, WlOutput ");  output := GetU32();  wi(output)
  ELSIF EventOp = 1 (*leave*)                      THEN
    ws(" leave, WlOutput ");  output := GetU32();  wi(output)
  ELSIF EventOp = 2 (*preferred buffer scale*)     THEN
    ws(" preferred buffer scale, factor ");  scale := GetU32();  wi(scale)
  ELSIF EventOp = 3 (*preferred buffer transform*) THEN
    ws(" preferred buffer transform ");  transform := GetU32();  wi(transform)
  ELSE SkipEvent
  END;
  wsn(".");
END HandleSurfaceEvent;


PROCEDURE HandlePointerEvent;
VAR
  time, button, state, key, serial, surface, x, y: INTEGER;
BEGIN
  IF EventOp = 2(*motion*) THEN

    time   := GetU32();
    MouseX := GetU32() DIV 256;  (*Wayland returns coordinates in 24.8 fixed*)
    MouseY := GetU32() DIV 256;  (*Wayland returns coordinates in 24.8 fixed*)
    (*
    ws("mouse x ");  wfix(x);  ws(", y ");  wfix(y);  wsn(".");
    DrawPending := TRUE;
    *)

  ELSIF EventOp = 3(*button*) THEN

    Serial := GetU32();  time  := GetU32();
    button := GetU32();  state := GetU32();
    key := 0;
    IF    button = 273 THEN key := 0  (*right*)
    ELSIF button = 274 THEN key := 1  (*middle*)
    ELSIF button = 272 THEN key := 2  (*left*)
    END;
    IF button # 0 THEN
      IF state = 1 THEN INCL(MouseKeys, key) ELSE EXCL(MouseKeys, key) END
    END;

    (*
    ws("button ");  wi(button);  ws(", state ");  wi(state);
    ws(", MouseKeys ");  wh(SYSTEM.VAL(INTEGER, MouseKeys));  wsn("H.");
    *)

  ELSIF EventOp = 0(*enter*) THEN
    serial := GetU32();  surface := GetU32();
    x      := GetU32();  y       := GetU32();
    wsn("Pointer enter");

    RHeader(WlPointer, 0(*set cursor*));
    R32(serial);  R32(0);  R32(0);  R32(0);  (*set null pointer surface*)

  ELSIF EventOp = 1(*leave*) THEN
    serial := GetU32();  surface := GetU32();
    wsn("Pointer leave");

  ELSE SkipEvent
  END
END HandlePointerEvent;


PROCEDURE AddKey(key: BYTE);
BEGIN IF ~KeyFull THEN
  Keys[KeyIn] := key;
  KeyIn       := (KeyIn + 1) MOD KeyBufSize;
  KeyFull     := KeyIn = KeyOut
END END AddKey;

PROCEDURE HandleKeyboardEvent;
VAR time, key, state: INTEGER;  scancode: BYTE;
BEGIN
  IF EventOp = 3(*key*) THEN
    Serial := GetU32();  time := GetU32();  key := GetU32();  state := GetU32();
    IF key < 128 THEN
      SYSTEM.GET(KCtoScan + key, scancode);
      IF scancode # 0 THEN
        IF state = 0 THEN AddKey(0F0H) END;  (*keyup*)
        AddKey(scancode)
      END
    END
  ELSE SkipEvent
  END
END HandleKeyboardEvent;


PROCEDURE RegisterGlobal(name: ARRAY OF CHAR;  namenum, version: INTEGER;  VAR global: INTEGER);
BEGIN
  global := AllocId();
  RHeader(WlRegistry, 0);  (*0 = bind*)
  R32(namenum);  RString(name);  R32(version);  R32(global);
  ws("Global '");  ws(name);  ws("', version ");  wi(version);
  ws(", namenum ");  wi(namenum);
  ws(", resistered as ");  wi(global);  wsn(".")
END RegisterGlobal;


PROCEDURE HandleWaylandEvent;
VAR
  namenum:      INTEGER;
  name:         ARRAY 100 OF CHAR;
  version:      INTEGER;
  config:       INTEGER;
  id, code:     INTEGER;
  format:       INTEGER;
  capabilities: SET;
  w, h:         INTEGER;
  time:         INTEGER;
BEGIN
  IF (EventId = WlRegistry)  &  (EventOp = 0) THEN  (*register global*)

    namenum := GetU32();  GetString(name);  version := GetU32();
    IF    name = "wl_shm"        THEN RegisterGlobal(name, namenum, version, WlShm)
    ELSIF name = "xdg_wm_base"   THEN RegisterGlobal(name, namenum, version, XdgWmBase)
    ELSIF name = "wl_compositor" THEN RegisterGlobal(name, namenum, version, WlCompositor)
    ELSIF name = "wl_output"     THEN RegisterGlobal(name, namenum, version, WlOutput)
    ELSIF name = "wl_seat"       THEN RegisterGlobal(name, namenum, version, WlSeat);
    ELSE ws("Global '");  ws(name);  wsn("' not registered.")
    END

  ELSIF (EventId = WlRegistry)  &  (EventOp = 1) THEN  (*remove global*)

    namenum := GetU32();
    ws("Remove global ");  wi(namenum);  wsn(".");

  ELSIF (EventId = Display)  &  (EventOp = 0) THEN  (*error*)

    id := GetU32();  code := GetU32();  GetString(name);
    ws("Error: target id ");  wi(id);  ws(", code "); wi(code);
    ws(", '");  ws(name);  Fail("'.");

  ELSIF (EventId = WlSeat)  &  (EventOp = 0(*capabilities*)) THEN

    capabilities := SYSTEM.VAL(SET, GetU32());

    IF 0 IN capabilities THEN  (*pointer*)
      WlPointer := AllocId();
      RHeader(WlSeat, 0(*getpointer*));  R32(WlPointer);
    (*ws("Registered global ");  wi(WlPointer);  wsn(" as WlPointer.");*)
    END;

    IF 1 IN capabilities THEN  (*keyboard*)
      WlKeyboard := AllocId();
      RHeader(WlSeat, 1(*getkeyboard*));  R32(WlKeyboard);
    (*ws("Registered global ");  wi(WlKeyboard);  wsn(" as WlKeyboard.");*)
    END;

    IF 2 IN capabilities THEN  (*touch*)
    END;

  ELSIF (EventId = XdgSurface)  &  (EventOp = 0(*configure surface*)) THEN

    config := GetU32();
    RHeader(XdgSurface, 4(*ack configure*));  R32(config);
    SurfaceConfigured := TRUE;

  ELSIF EventId = FrameCallback THEN

    time := GetU32();
    FrameRequested := TRUE

  ELSIF (EventId = XdgWmBase)  &  (EventOp = 0(*ping*)) THEN

    RHeader(XdgWmBase, 3(*pong*));  R32(GetU32());

  ELSIF (EventId = XdgToplevel)  &  (EventOp = 1) THEN Shutdown := TRUE

  ELSIF EventId = WlKeyboard THEN HandleKeyboardEvent
  ELSIF EventId = WlPointer  THEN HandlePointerEvent
  ELSIF EventId = WlOutput   THEN HandleOutputEvent
  ELSIF EventId = WlSurface  THEN HandleSurfaceEvent

  ELSIF (EventId = Display)      &  (EventOp = 1(*delete id*)) THEN SkipEvent
  ELSIF (EventId = WlShm)        &  (EventOp = 0(*format*))    THEN SkipEvent
  ELSIF (EventId = WlSeat)       &  (EventOp = 1(*name*))      THEN SkipEvent
  ELSIF (EventId = XdgToplevel)  &  (EventOp = 0(*configure*)) THEN SkipEvent

  ELSE UnhandledEvent
  END
END HandleWaylandEvent;


PROCEDURE CreateShmPoolAndBuffer;
CONST
  SOLSOCKET = 1;
  SCMRIGHTS = 1;
TYPE
  request  = RECORD-
    shm:     SYSTEM.CARD32;
    opcode:  SYSTEM.CARD16; size:     SYSTEM.CARD16;
    id:      SYSTEM.CARD32; poolsize: SYSTEM.CARD32;
  END;
  iovector = RECORD-
    base:    INTEGER;       len:      INTEGER
  END;
  cmessage = RECORD-
    len:     INTEGER;
    level:   SYSTEM.INT32;  type:     SYSTEM.INT32;
    fd:      INTEGER;
  END;
  message  = RECORD-
    name:    INTEGER;       namelen:  INTEGER;
    iov:     INTEGER;       iovlen:   INTEGER;
    control: INTEGER;       ctrllen:  INTEGER;
    flags:   INTEGER
  END;
VAR
  req: request;  iovec: iovector;  cmsg: cmessage;  msg: message;
BEGIN
  SendFlush;
  H.ZeroFill(req);  H.ZeroFill(iovec);  H.ZeroFill(cmsg);  H.ZeroFill(msg);
  WlShmPool := AllocId();

  req.shm     := WlShm;              req.opcode   := 0;          req.size := 16;
  req.id      := WlShmPool;          req.poolsize := ShmPoolSize;
  iovec.base  := SYSTEM.ADR(req);    iovec.len    := SYSTEM.SIZE(request);
  cmsg.fd     := ShmFd;              cmsg.len     := SYSTEM.SIZE(cmessage);
  cmsg.level  := SOLSOCKET;          cmsg.type    := SCMRIGHTS;
  msg.iov     := SYSTEM.ADR(iovec);  msg.iovlen   := 1;
  msg.control := SYSTEM.ADR(cmsg);   msg.ctrllen  := SYSTEM.SIZE(cmessage);
  IF syssendmsg(Socket, SYSTEM.ADR(msg), 0) <= 0 THEN
    Fail("Could not send shm create pool request.");
  END(*(*ws("Registered global ");  wi(WlShmPool);  wsn(" as WlShmPool.");*)*)
END CreateShmPoolAndBuffer;


(* ---------------------- Dirty rectangle accumulation ---------------------- *)

PROCEDURE Dirty*(x, y, w, h: INTEGER);
BEGIN
  ASSERT(h >= 0);
  IF y     < Dirtybottom THEN Dirtybottom := y     END;  (*lowest affected row*)
  IF y + h > Dirtytop    THEN Dirtytop    := y + h END;  (*highest row + 1*)
END Dirty;

PROCEDURE Quit*; BEGIN Shutdown := TRUE END Quit;


(* ---------------------------- Window painting ----------------------------- *)


PROCEDURE FG(adr: INTEGER);
BEGIN SYSTEM.PUT(adr, SYSTEM.VAL(SYSTEM.CARD32, Foreground)) END FG;

PROCEDURE BG(adr: INTEGER);
BEGIN SYSTEM.PUT(adr, SYSTEM.VAL(SYSTEM.CARD32, Background)) END BG;

PROCEDURE PaintRow(y: INTEGER);
VAR
  src, dst, x: INTEGER;
  buf:         BYTE;
BEGIN  ASSERT(Width MOD 8 = 0);
  src := SYSTEM.ADR(Bits[y*Stride]);   (*start of row in Oberon bitmap*)
  dst := ShmPoolData + (Height - 1 - y) * Width * 4;  (*start of row in Wayland bitmap*)
  x := 0;
  WHILE x < Width DO
    IF x MOD 8 = 0 THEN
      SYSTEM.GET(src, buf); INC(src)
    ELSE
      buf := buf DIV 2
    END;
    IF buf MOD 2 = 0 THEN BG(dst) ELSE FG(dst) END;
    INC(x);  INC(dst, 4)
  END
END PaintRow;


PROCEDURE PaintWindow;
VAR y: INTEGER;
BEGIN
  ASSERT(Dirtybottom < Dirtytop);
  ASSERT(FrameRequested);
  RHeader(WlSurface, 1(*attach*));  R32(WlBuffer);  R32(0);  R32(0);
  FOR y := Dirtybottom TO Dirtytop - 1 DO PaintRow(y) END;
  RHeader(WlSurface, 9);  (*9 = damage buffer*)
  R32(0);  R32(Height - Dirtytop);  R32(Width);  R32(Dirtytop - Dirtybottom);
  RHeader(WlSurface, 3(*frame*));  R32(FrameCallback);
  RHeader(WlSurface, 6);   (*commit*)
  Dirtybottom := Height;  Dirtytop := 0;  FrameRequested := FALSE;
END PaintWindow;


(* ----------------------------- Event handling ----------------------------- *)

PROCEDURE PollWaylandEvent(timeout: INTEGER): BOOLEAN;  (*returns whether event ready*)
VAR
  res: BOOLEAN;
  pollfd: RECORD
    fd:      SYSTEM.INT32;
    events:  SYSTEM.CARD16;
    revents: SYSTEM.CARD16;
  END;
BEGIN
  SendFlush;
  res := NextWaylandEventReady();
  IF ~res THEN
    pollfd.fd      := Socket;
    pollfd.events  := 1;   (* POLLIN *)
    pollfd.revents := 0;
    res := syspoll(SYSTEM.ADR(pollfd), 1, timeout) # 0
  END
RETURN res END PollWaylandEvent;


PROCEDURE ProcessOneEvent (): INTEGER;  (* 0 - none available, 1 - processed *)
VAR res: INTEGER;
BEGIN res := 0;
  IF NextWaylandEventReady() THEN
    res := 1;
    NextWaylandEvent;  HandleWaylandEvent
  ELSIF (Dirtybottom < Height) & FrameRequested THEN
    res := 1;
    PaintWindow;
    WHILE ~FrameRequested DO NextWaylandEvent;  HandleWaylandEvent END;
  END
RETURN res END ProcessOneEvent;


PROCEDURE ProcessAllPendingEvents;
BEGIN
  SendFlush;
  WHILE ProcessOneEvent() # 0 DO END
END ProcessAllPendingEvents;


PROCEDURE WaitMsgOrTime*(time: INTEGER);  (* Waits for time (ms) OR message in queue *)
BEGIN
  SendFlush;
  IF Shutdown OR (Dirtybottom < Height) OR PollWaylandEvent(time) THEN END
END WaitMsgOrTime;


(* ----------------- keyboard and mouse hardware emulation ------------------ *)

PROCEDURE KeyReady*(): BOOLEAN;
BEGIN ProcessAllPendingEvents;
RETURN (KeyIn # KeyOut) OR KeyFull END KeyReady;

PROCEDURE GetKey*(VAR key: BYTE);
BEGIN
  ProcessAllPendingEvents;
  ASSERT((KeyIn # KeyOut) OR KeyFull);
  key     := Keys[KeyOut];
  KeyOut  := (KeyOut + 1) MOD KeyBufSize;
  KeyFull := FALSE
END GetKey;

PROCEDURE Mouse*(): INTEGER;
VAR res: INTEGER;
BEGIN
  ProcessAllPendingEvents;  (*ws("Gui.Mouse -> "); wh(ORD(MouseState)); wsn("H.");*)
  res := MouseX MOD 1000H
       + (Height-1-MouseY) MOD 1000H * 1000H
       + SYSTEM.VAL(INTEGER, MouseKeys) * 1000000H
       + 8000000H  (*=>in window*);
RETURN res END Mouse;


(* -------------------------- Desktop interaction --------------------------- *)

PROCEDURE Minimise*;
BEGIN RHeader(XdgToplevel, 13 (*setminimized*)) END Minimise;

PROCEDURE MoveWindow*;
BEGIN
  RHeader(XdgToplevel, 5 (*move*));  R32(WlSeat);  R32(Serial);
  MouseKeys := {}
END MoveWindow;


(* ----------------------------- Initialization ----------------------------- *)

BEGIN
  KCtoScan := SYSTEM.ADR($   00 76 16 1E 26 25 2E 36
    3D 3E 46 45 4E 55 66 0D  15 1D 24 2D 2C 35 3C 43
    44 4D 54 5B 5A 14 1C 1B  23 2B 34 33 3B 42 4B 4C
    52 0E 12 5D 1A 22 21 2A  32 31 3A 41 49 4A 59 7C
    11 29 58 05 06 04 0C 03  0B 83 0A 01 09 77 7E 00
    00 00 7B 00 00 00 79 00  00 00 00 00 00 00 61 78
    07 00 00 00 00 00 00 00  00 00 00 00 00 00 00 00
    00 00 00 00 00 00 00 71  00 00 00 00 00 00 00 00
    00 00 00 00 00 00 00 00  00 00 00 00 00 00 00 00
    00 00 00 00 00 00 00 00  00 00 00 00 00 00 00 00
    00 00 00 00 00 00 00 00  00 00 00 00 00 00 00 00
    00 00 00 00 00 00 00 00  00 00 00 00 00 00 00 00
    00 00 00 00 00 00 00 00  00 00 00 00 00 00 00 00
    00 00 00 00 00 00 00 00  00 00 00 00 00 00 00 00
    00 00 00 00 00 00 00 00  00 00 00 00 00 00 00 00
    00 00 00 00 00 00 00 00  00 00 00 00 00 00 00 00$);

  SendOut  := 0;  SendHeader := 0;  ReceiveLen := 0;  ReceiveOut := 0;
  EventOut := 0;  EventId    := 0;  EventOp    := 0;  EventSize  := 0;
  Display  := 1;  LatestId   := 1;
  MouseX   := 0;  MouseY     := 0;  MouseKeys  := {};

  SurfaceConfigured := FALSE;
  FrameRequested    := FALSE;
  Dirtybottom       := 0;
  Dirtytop          := Height;
  Shutdown          := FALSE;

  BitmapAddress     := SYSTEM.ADR(Bits);
  H.ZeroFill(Bits);

  Connect;

  CreateSharedMemoryFile;

  (*Trigger rigistry load*)
  WlRegistry := AllocId();
  RHeader(Display, 1);  R32(WlRegistry);
  (*ws("Registered global ");  wi(WlRegistry);  wsn(" as WlRegistry.");*)

  (*Process events until registration complete*)
  WHILE (WlCompositor = 0) OR (WlShm = 0) OR (XdgWmBase = 0) DO
    NextWaylandEvent;  HandleWaylandEvent;
  END;

  (*Create compositor surface and make it the toplevel xdg surface*)
  WlSurface := AllocId();
  RHeader(WlCompositor, 0(*Create surface*));  R32(WlSurface);
  (*ws("Registered global ");  wi(WlSurface);  wsn(" as WlSurface.");*)

  XdgSurface := AllocId();
  RHeader(XdgWmBase, 2(*GetSurface*));  R32(XdgSurface);  R32(WlSurface);
  (*ws("Registered global ");  wi(XdgSurface);  wsn(" as XdgSurface.");*)

  XdgToplevel := AllocId();
  RHeader(XdgSurface, 1(*GetToplevel*));  R32(XdgToplevel);
  (*ws("Registered global ");  wi(XdgToplevel);  wsn(" as XdgToplevel.");*)

  RHeader(WlSurface, 6);      (*6 = Commit surface*)

  (*Process events until surface configured*)
  WHILE ~SurfaceConfigured DO NextWaylandEvent();  HandleWaylandEvent() END;
  (*wsn("** surface configured **");*)

  (*Pass shared memory to Wayland*)
  CreateShmPoolAndBuffer;

  WlBuffer := AllocId();
  RHeader(WlShmPool, 0(*CreateBuffer*));  R32(WlBuffer);  R32(0);
  R32(Width);  R32(Height);  R32(Width * 4);  R32(1(*xrgb8888*));
  (*ws("Registered global ");  wi(WlBuffer);  wsn(" as WlBuffer.");*)

  (*Render and commit initial surface*)
  RHeader(WlSurface, 1(*attach*));  R32(WlBuffer);  R32(0);  R32(0);
  RHeader(WlSurface, 9);  R32(0);  R32(0);  R32(Width);  R32(Height);  (*9 = damage buffer*)
  FrameCallback := AllocId();
  RHeader(WlSurface, 3(*frame*));  R32(FrameCallback);
  (*ws("Registered global ");  wi(FrameCallback);  wsn(" as FrameCallback.");*)
  RHeader(WlSurface, 6);  (*6 = commit*)
  WHILE ~FrameRequested DO NextWaylandEvent;  HandleWaylandEvent END;

  (*Render and commit again - WSL needs this, not sure why, maybe priming double buffering?*)
  FrameRequested := FALSE;
  RHeader(WlSurface, 1(*attach*));  R32(WlBuffer);  R32(0);  R32(0);
  RHeader(WlSurface, 9); R32(0); R32(0); R32(Width); R32(Height);  (*9 = damage buffer*)
  RHeader(WlSurface, 3(*frame*));  R32(FrameCallback);
  RHeader(WlSurface, 6);  (*6 = commit*)
  WHILE ~FrameRequested DO NextWaylandEvent;  HandleWaylandEvent END;

  RHeader(XdgToplevel, 2 (*set title*));  RString("Oberon");
END Gui.

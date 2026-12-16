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
  Trace:         BOOLEAN;
  KeyState:      SET;

  Socket:        INTEGER;

  SendBuffer:    ARRAY 2048 OF BYTE;
  SendOut:       INTEGER;
  SendHeader:    INTEGER;

  ReceiveBuffer: ARRAY ReceiveBufferLength OF BYTE;
  ReceiveLen:    INTEGER;  (*extent of data loaded in receive buffer*)
  ReceiveOut:    INTEGER;  (*offset of next data to read from event*)
  EventOut:      INTEGER;  (*offset of start of current event in receive buffer*)
  EventId:       INTEGER;  (*current Event header content*)
  EventOp:       INTEGER;
  EventSize:     INTEGER;

  ShmFd:         INTEGER;  (*shared memory*)
  ShmPoolData:   INTEGER;

  WlCompositor:  INTEGER;
  WlShm:         INTEGER;
  WlOutput:      INTEGER;
  XdgWmBase:     INTEGER;
  WlSeat:        INTEGER;

  LatestId:      INTEGER;
  DeletedId:     INTEGER;  (*retain just one deleted id for reuse*)
  Display:       INTEGER;

  WlRegistry:    INTEGER;
  WlShmPool:     INTEGER;
  WlBuffer1:     INTEGER;
  WlBuffer2:     INTEGER;
  XdgToplevel:   INTEGER;
  XdgSurface:    INTEGER;
  WlSurface:     INTEGER;
  WlPointer:     INTEGER;
  WlKeyboard:    INTEGER;

  FrameCallback: INTEGER;
  SyncCallback:  INTEGER;

  (*Wayland state*)
  Serial:         INTEGER;  (*input event serial for move*)
  Shutdown*:      BOOLEAN;
  ReleasedBuffer: INTEGER;
  Synced:         BOOLEAN;

  (*Oberon state*)
  MouseX:       INTEGER;
  MouseY:       INTEGER;
  MouseKeys:    SET;
  Keys:         ARRAY KeyBufSize OF BYTE;  (* Scancodes *)
  KeyFull:      BOOLEAN;
  KeyIn:        INTEGER;
  KeyOut:       INTEGER;

  KCtoScan:     INTEGER;  (* Address of table, index in [8..255] *)

  DirtyBottom:  INTEGER;  (* aka y      -  y increases from bottom to top *)
  DirtyTop:     INTEGER;  (* aka y + h  -  y increases from bottom to top *)
  DirtyLeft:    INTEGER;
  DirtyRight:   INTEGER;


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

PROCEDURE dumpmem(adr, len: INTEGER);
VAR i: INTEGER; b: BYTE;
BEGIN
  WHILE i < len DO
    SYSTEM.GET(adr+i, b);
    whr(b,2,"0");
    IF (i MOD 4 = 3) & (i < len-1) THEN wc(" ") END;
    INC(i)
  END
END dumpmem;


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

  Socket := syssocket(AFUNIX, SOCKSTREAM, 0);  ASSERT(Socket >= 0);

  SYSTEM.PUT(SYSTEM.ADR(addr), SYSTEM.VAL(SYSTEM.INT16, AFUNIX));
  len := H.Length(path);  ASSERT(len + 2 <= LEN(addr));
  SYSTEM.COPY(SYSTEM.ADR(path), SYSTEM.ADR(addr[2]), len);
  rv := sysconnect(Socket, SYSTEM.ADR(addr), len + 2);  ASSERT(rv = 0);
END Connect;


(* ---------------------------- Buffer debugging ---------------------------- *)

PROCEDURE wid(id: INTEGER);
BEGIN
  IF    id = Display         THEN ws("Display")
  ELSIF id = WlRegistry      THEN ws("WlRegistry")
  ELSIF id = WlShm           THEN ws("WlShm")
  ELSIF id = WlShmPool       THEN ws("WlShmPool")
  ELSIF id = WlBuffer1       THEN ws("WlBuffer1")
  ELSIF id = WlBuffer2       THEN ws("WlBuffer2")
  ELSIF id = XdgWmBase       THEN ws("XdgWmBase")
  ELSIF id = XdgToplevel     THEN ws("XdgToplevel")
  ELSIF id = XdgSurface      THEN ws("XdgSurface")
  ELSIF id = WlSurface       THEN ws("WlSurface")
  ELSIF id = WlCompositor    THEN ws("WlCompositor")
  ELSIF id = WlSeat          THEN ws("WlSeat")
  ELSIF id = WlOutput        THEN ws("WlOutput")
  ELSIF id = WlPointer       THEN ws("WlPointer")
  ELSIF id = WlKeyboard      THEN ws("WlKeyboard")
  ELSIF id = FrameCallback   THEN ws("FrameCallback")
  ELSIF id = SyncCallback    THEN ws("SyncCallback")
  ELSE ws("??")
  END;
  ws("@");  wi(id)
END wid;

PROCEDURE wsat(adr, len: INTEGER);
VAR ch: CHAR;
BEGIN
  WHILE len > 0 DO SYSTEM.GET(adr, ch);  wc(ch);  INC(adr);  DEC(len) END
END wsat;

PROCEDURE warr(adr, len: INTEGER);
VAR by: BYTE;
BEGIN
  WHILE len > 0 DO
    SYSTEM.GET(adr, by);
    whr(by,2,"0");
    INC(adr);  DEC(len);
    IF len > 0 THEN ws(" ") END
  END
END warr;

PROCEDURE wfix(f: INTEGER);
BEGIN wi(f DIV 256);  wc(".");  wir(f MOD 256 * 1000 DIV 256, 3, "0") END wfix;

PROCEDURE wfmt(fmt: ARRAY OF CHAR;  adr, size: INTEGER);
VAR i, l, lim: INTEGER;  u: SYSTEM.CARD32;
BEGIN
  ws("(");
  i := 0;  l := H.Length(fmt);  lim := adr+size;
  WHILE i < l DO
    SYSTEM.GET(adr, u);
    IF    fmt[i] = "h" THEN wh(u);    ws("H");  INC(adr,4)
    ELSIF fmt[i] = "i" THEN wi(u);    INC(adr,4)
    ELSIF fmt[i] = "f" THEN wfix(u);  INC(adr,4)
    ELSIF fmt[i] = "s" THEN
      ws("'");  wsat(adr+4, u);  ws("'");
      INC(adr, (u+7) DIV 4 * 4)
    ELSIF fmt[i] = "a" THEN
      ws("[");  warr(adr+4, u);  ws("]");
      INC(adr, (u+7) DIV 4 * 4)
    ELSE wc(fmt[i])
    END;
    INC(i);
    IF i < l THEN ws(", ") END
  END;
  ws(")");
  IF adr # lim THEN ws(" ** adr # lim **") END;
END wfmt;

PROCEDURE wreq(id, op, adr, size: INTEGER);
VAR fmt: ARRAY 20 OF CHAR;
BEGIN
  fmt := "";
  wid(id);  ws(".");
  IF    (id = Display)         & (op = 0) THEN ws("Sync");          fmt := "i"
  ELSIF (id = Display)         & (op = 1) THEN ws("GetRegistry");   fmt := "i"
  ELSIF (id = WlRegistry)      & (op = 0) THEN ws("Bind");          fmt := "isii"
  ELSIF (id = WlCompositor)    & (op = 0) THEN ws("CreateSurface"); fmt := "i"
  ELSIF (id = WlSurface)       & (op = 1) THEN ws("Attach");        fmt := "iii"
  ELSIF (id = WlSurface)       & (op = 3) THEN ws("Frame");         fmt := "i"
  ELSIF (id = WlSurface)       & (op = 6) THEN ws("Commit");        fmt := ""
  ELSIF (id = WlSurface)       & (op = 9) THEN ws("DamageBuffer");  fmt := "iiii"
  ELSIF (id = XdgWmBase)       & (op = 2) THEN ws("GetSurface");    fmt := "ii"
  ELSIF (id = XdgSurface)      & (op = 1) THEN ws("GetToplevel");   fmt := "i"
  ELSIF (id = WlSeat)          & (op = 0) THEN ws("GetPointer");    fmt := "i"
  ELSIF (id = WlSeat)          & (op = 1) THEN ws("GetKeyboard");   fmt := "i"
  ELSIF (id = XdgSurface)      & (op = 4) THEN ws("AckConfigure");  fmt := "i"
  ELSIF (id = WlShmPool)       & (op = 0) THEN ws("CreateBuffer");  fmt := "iiiiih"
  ELSIF (id = WlShmPool)       & (op = 1) THEN ws("Destroy");       fmt := ""
  ELSIF (id = WlPointer)       & (op = 0) THEN ws("SetCursor");     fmt := "iiii"
  ELSIF (id = XdgWmBase)       & (op = 3) THEN ws("Pong");          fmt := "i"
  ELSIF (id = XdgToplevel)     & (op = 2) THEN ws("SetTitle");      fmt := "s"
  ELSIF (id = WlBuffer1)       & (op = 0) THEN ws("Destroy");       fmt := ""
  ELSIF (id = WlBuffer2)       & (op = 0) THEN ws("Destroy");       fmt := ""
  ELSIF (id = WlShm)           & (op = 0) THEN ws("CreatePool");    fmt := "ii"
  ELSE ws("?");  wi(op);  ws("?")
  END;
  IF fmt # "" THEN wfmt(fmt, adr, size) END;
END wreq;

PROCEDURE wevt(id, op, adr, size: INTEGER);
VAR fmt: ARRAY 20 OF CHAR;
BEGIN
  fmt := "";
  wid(id);  ws(".");
  IF    (id = Display)       & (op = 0) THEN ws("Error");           fmt := "iis"
  ELSIF (id = Display)       & (op = 1) THEN ws("DeleteId");        fmt := "i"
  ELSIF (id = FrameCallback) & (op = 0) THEN ws("Done");            fmt := "i"
  ELSIF (id = SyncCallback)  & (op = 0) THEN ws("Done");            fmt := "i"
  ELSIF (id = WlKeyboard)    & (op = 0) THEN ws("Keymap");          fmt := "ii"
  ELSIF (id = WlKeyboard)    & (op = 1) THEN ws("Enter");           fmt := "iia"
  ELSIF (id = WlKeyboard)    & (op = 2) THEN ws("Leave");           fmt := "ii"
  ELSIF (id = WlKeyboard)    & (op = 3) THEN ws("Key");             fmt := "iiii"
  ELSIF (id = WlKeyboard)    & (op = 4) THEN ws("Modifiers");       fmt := "iiiii"
  ELSIF (id = WlKeyboard)    & (op = 5) THEN ws("RepeatInfo");      fmt := "ii"
  ELSIF (id = WlOutput)      & (op = 0) THEN ws("Geometry");        fmt := "iiiiissi"
  ELSIF (id = WlOutput)      & (op = 1) THEN ws("Mode");            fmt := "iiii"
  ELSIF (id = WlOutput)      & (op = 2) THEN ws("Done");            fmt := ""
  ELSIF (id = WlOutput)      & (op = 3) THEN ws("Scale");           fmt := "i"
  ELSIF (id = WlOutput)      & (op = 4) THEN ws("Name");            fmt := "s"
  ELSIF (id = WlOutput)      & (op = 5) THEN ws("Description");     fmt := "s"
  ELSIF (id = WlPointer)     & (op = 0) THEN ws("Enter");           fmt := "iiii"
  ELSIF (id = WlPointer)     & (op = 1) THEN ws("Leave");           fmt := "ii"
  ELSIF (id = WlPointer)     & (op = 2) THEN ws("Motion");          fmt := "iff"
  ELSIF (id = WlPointer)     & (op = 3) THEN ws("Button");          fmt := "iiii"
  ELSIF (id = WlPointer)     & (op = 4) THEN ws("Axis");            fmt := "iif"
  ELSIF (id = WlPointer)     & (op = 5) THEN ws("Frame");           fmt := ""
  ELSIF (id = WlPointer)     & (op = 6) THEN ws("AxisSource");      fmt := "i"
  ELSIF (id = WlPointer)     & (op = 7) THEN ws("AxisStop");        fmt := "ii"
  ELSIF (id = WlPointer)     & (op = 8) THEN ws("AxisDiscrete");    fmt := "ii"
  ELSIF (id = WlRegistry)    & (op = 1) THEN ws("RemoveGlobal");    fmt := "i"
  ELSIF (id = WlSeat)        & (op = 0) THEN ws("Capabilities");    fmt := "h"
  ELSIF (id = WlSeat)        & (op = 1) THEN ws("Name");            fmt := "s"
  ELSIF (id = WlShm)         & (op = 0) THEN ws("Format");          fmt := "h"
  ELSIF (id = WlSurface)     & (op = 0) THEN ws("Enter");           fmt := "i"
  ELSIF (id = WlSurface)     & (op = 2) THEN ws("PrefBufferScale"); fmt := "i"
  ELSIF (id = WlSurface)     & (op = 3) THEN ws("PrefBufTransfrm"); fmt := "i"
  ELSIF (id = XdgSurface)    & (op = 0) THEN ws("Configure");       fmt := "i"
  ELSIF (id = WlBuffer1)     & (op = 0) THEN ws("Release");         fmt := ""
  ELSIF (id = WlBuffer2)     & (op = 0) THEN ws("Release");         fmt := ""
  ELSIF (id = XdgToplevel)   & (op = 0) THEN ws("Configure");       fmt := "iia"
  ELSIF (id = XdgToplevel)   & (op = 1) THEN ws("Close");           fmt := ""
  ELSIF (id = XdgToplevel)   & (op = 2) THEN ws("ConfigureBounds"); fmt := "ii"
  ELSIF (id = XdgToplevel)   & (op = 3) THEN ws("WmCapabilities");  fmt := "a"
  ELSIF (id = XdgWmBase)     & (op = 0) THEN ws("Ping");            fmt := "i"
  ELSIF (id = WlRegistry)    & (op = 0) THEN ws("RegisterGlobal");  fmt := "isi"
  ELSE ws("?");  wi(op);  ws("?")
  END;
  IF fmt # "" THEN wfmt(fmt, adr, size) END;
END wevt;


PROCEDURE DumpBuffer(buf:         ARRAY OF BYTE;
                     offset, len: INTEGER;
                     label:       ARRAY OF CHAR;
                     wbid:        PROCEDURE(id, op, adr, size: INTEGER));
VAR
  off, lim, rql, adr: INTEGER;
  id:                 SYSTEM.CARD32;
  op, size:           SYSTEM.CARD16;
BEGIN
  lim := offset + len;
  off := offset;
  WHILE off < lim DO
    ws(label);  ws("[");  wir(off, 3, " ");  ws("] l");
    rql  := lim - offset;
    size := rql;
    IF rql < 4 THEN
      wir(rql,2,"0");  wsn(": ?.? content missing.")
    ELSE
      adr := SYSTEM.ADR(buf[off]);
      SYSTEM.GET(adr, id);
      IF rql < 6 THEN
        wir(rql,2,"0");  ws(": ");  wid(id);  wsn(".? content missing.")
      ELSE
        SYSTEM.GET(adr+4, op);
        IF rql < 8 THEN
          wir(rql,2,"0");  ws(": ");  wbid(id, op, adr+8, rql-8);  wsn(" content missing.");
        ELSE
          SYSTEM.GET(adr+6, size);
          IF rql < size THEN
            wir(rql,2,"0");  ws(": ");  wbid(id, op, adr+8, rql-8);  wsn(" content clipped.");
          ELSE
            wir(size,2,"0");  ws(": ");  wbid(id, op, adr+8, size-8);  wsn(".");
          END
        END
      END
    END;
    INC(off, size)
  END
END DumpBuffer;

PROCEDURE DumpRequestBuffer(buf: ARRAY OF BYTE; offset, len: INTEGER);
BEGIN
  ws("-> Send request buffer: offset ");  wi(offset);  ws(", len ");  wi(len);  wsn(".");
  DumpBuffer(buf, offset, len, "-> ", wreq);
END DumpRequestBuffer;

PROCEDURE DumpEventBuffer(buf: ARRAY OF BYTE; offset, len: INTEGER);
BEGIN
  ws("<- Receive event buffer: offset ");  wi(offset);  ws(", len ");  wi(len);  wsn(".");
  DumpBuffer(buf, offset, len, "<- ", wevt);
END DumpEventBuffer;


(* ------------------------ Buffered request sending ------------------------ *)

PROCEDURE SendUnbuffered(buf: ARRAY OF BYTE; offset, len: INTEGER);
VAR rv: INTEGER;
BEGIN  ASSERT(offset + len <= LEN(buf));
  IF Trace THEN DumpRequestBuffer(buf, offset, len) END;
  IF len > 0 THEN
    rv := syswrite(Socket, SYSTEM.ADR(buf) + offset, len);
    IF    rv < 0       THEN H.Trap(-1, "Write to Wayland server failed.")
    ELSIF rv < SendOut THEN H.Trap(-1, "Incomplete write to Wayland server.")
    END
  END
END SendUnbuffered;


PROCEDURE FixupHeaderSize;
VAR size: SYSTEM.CARD16;
BEGIN
  IF SendOut > SendHeader THEN
    size := SendOut - SendHeader;
    SYSTEM.PUT(SYSTEM.ADR(SendBuffer[SendHeader]) + 6, size);
  END;
  SendHeader := SendOut
END FixupHeaderSize;


PROCEDURE SendFlush;
BEGIN
  FixupHeaderSize;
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

PROCEDURE S16(i: INTEGER); BEGIN SendBuf(i, 0, 2) END S16;
PROCEDURE S32(i: INTEGER); BEGIN SendBuf(i, 0, 4) END S32;

PROCEDURE SendStr(str: ARRAY OF CHAR);
VAR
  u32: SYSTEM.CARD32;
  i:   INTEGER;
  len: INTEGER;
BEGIN
  len := H.Length(str)+1;  (*including zero terminator*)
  S32(len);
  WHILE i < len DO
    SYSTEM.GET(SYSTEM.ADR(str[i]), u32);  S32(u32);  INC(i, 4)
  END
END SendStr;


PROCEDURE SendHdr(id, opcode: INTEGER);
BEGIN  ASSERT(id > 0);
  FixupHeaderSize;  (*fix size of previous header, if any*)
  S32(id);  S16(opcode);
  S16(0);           (*size filled later by FixupHeaderSize above*)
END SendHdr;


(* ------------------------ Buffered event reception ------------------------ *)

PROCEDURE Rcv16(VAR i: INTEGER);
VAR u16: SYSTEM.CARD16;
BEGIN
  SYSTEM.GET(SYSTEM.ADR(ReceiveBuffer[ReceiveOut]), u16);
  INC(ReceiveOut, 2);
  i := u16
END Rcv16;

PROCEDURE Rcv32(VAR i: INTEGER);
VAR u32: SYSTEM.CARD32;
BEGIN
  SYSTEM.GET(SYSTEM.ADR(ReceiveBuffer[ReceiveOut]), u32);
  INC(ReceiveOut, 4);
  i := u32
END Rcv32;

PROCEDURE GetString(VAR str: ARRAY OF CHAR);
VAR
  i:   INTEGER;
  len: INTEGER;
  u32: SYSTEM.CARD32;
BEGIN
  ASSERT(LEN(str) MOD 4 = 0);  (*we copy string content 4 bytes at a time*)
  Rcv32(len);
  IF len > LEN(str) THEN Fail("Event string longer than buffer.") END;
  i := 0;
  WHILE i < len DO
    Rcv32(u32);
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

  IF Trace THEN DumpEventBuffer(ReceiveBuffer, 0, ReceiveLen) END;

  IF ReceiveLen < 8 THEN Fail("Read incomplete header from Wayland socket.") END;

  EventOut   := 0;
  ReceiveOut := 0;
  Rcv32(EventId);
  Rcv16(EventOp);
  Rcv16(EventSize);

  IF EventSize > ReceiveLen THEN Fail("Read incomplete event from Wayland socket.") END;
END LoadReceiveBuffer;


PROCEDURE NextWaylandEvent;  (*Position buffer to next event, reloading if necessary*)
VAR eout, rout, size: INTEGER;
BEGIN
  eout := EventOut;  rout := ReceiveOut;  size := EventSize;

  ASSERT(   (ReceiveLen = 0) & (eout = 0) & (size = 0)      (*initially*)
         OR (size >= 8) & (eout + size <= ReceiveLen));  (*complete event present*)

  IF eout + size # rout THEN
    ws("** Event ");  wid(EventId);
    ws(", op ");  wi(EventOp);
    ws(" incompletely processed, eout ");  wi(eout);
    ws(", size ");  wi(size);
    ws(", eout+size ");  wi(eout+size);
    ws(", rout ");  wi(rout);  wsn(".");
  END;

  INC(EventOut, EventSize);  (*Advance over current event (if any)*)

  IF EventOut + 8 > ReceiveLen THEN LoadReceiveBuffer
  ELSE
    ReceiveOut := EventOut;
    Rcv32(EventId);
    Rcv16(EventOp);
    Rcv16(EventSize);
    IF EventOut + EventSize > ReceiveLen THEN LoadReceiveBuffer END
  END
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

  fname := "/dev/shm/wayland-test-";
  REPEAT
    H.IntToHex(tv.sec,  num);  H.Append(num, fname);
    H.IntToHex(tv.nsec, num);  H.Append(num, fname);
    fd := sysopen(SYSTEM.ADR(fname), fflags, 6 * 64);  (*6*64 = 600 octal*)
    INC(tv.nsec);
  UNTIL fd # EEXIST;
  IF fd < 0 THEN Fail("Could not create shared memory file.") END;
  ASSERT(sysunlink(SYSTEM.ADR(fname)) = 0);

  (*Set size and map to memory*)
  ASSERT(sysftruncate(fd, ShmPoolSize) >= 0);
  mem := sysmmap(0, ShmPoolSize, PROTREAD+PROTWRITE, MAPSHARED, fd, 0);
  IF mem < 0 THEN Fail("Could not map shared memory.") END;

  (*Clear shared memory*)
  ASSERT(ShmPoolSize MOD 8 = 0);
  i := 0;  WHILE i < ShmPoolSize DO SYSTEM.PUT(mem+i, 0);  INC(i, 8) END;

  ShmFd       := fd;
  ShmPoolData := mem;
END CreateSharedMemoryFile;


(* ----------------------------- Id management ------------------------------ *)

PROCEDURE AllocId(VAR id: INTEGER);
BEGIN
  IF DeletedId > 0 THEN
    id := DeletedId;  DeletedId := 0
  ELSE
    INC(LatestId);  id := LatestId
  END
END AllocId;

PROCEDURE DeleteId(id: INTEGER);
BEGIN
  (*ws("Deleteing id ");  wid(id);  wsn(".");*)
  IF    id = Display         THEN Display       := 0
  ELSIF id = WlRegistry      THEN WlRegistry    := 0
  ELSIF id = WlShm           THEN WlShm         := 0
  ELSIF id = WlShmPool       THEN WlShmPool     := 0
  (* BUffers are managed via buffern.Release
  ELSIF id = WlBuffer1       THEN WlBuffer1     := 0
  ELSIF id = WlBuffer2       THEN WlBuffer2     := 0
  *)
  ELSIF id = XdgWmBase       THEN XdgWmBase     := 0
  ELSIF id = XdgToplevel     THEN XdgToplevel   := 0
  ELSIF id = XdgSurface      THEN XdgSurface    := 0
  ELSIF id = WlSurface       THEN WlSurface     := 0
  ELSIF id = WlCompositor    THEN WlCompositor  := 0
  ELSIF id = WlSeat          THEN WlSeat        := 0
  ELSIF id = WlOutput        THEN WlOutput      := 0
  ELSIF id = WlPointer       THEN WlPointer     := 0
  ELSIF id = WlKeyboard      THEN WlKeyboard    := 0
  ELSIF id = FrameCallback   THEN FrameCallback := 0
  ELSIF id = SyncCallback    THEN SyncCallback  := 0
  END;
  DeletedId := id;
END DeleteId;


(* ---------------------------- Window painting ----------------------------- *)

PROCEDURE FG(adr: INTEGER);
BEGIN SYSTEM.PUT(adr, SYSTEM.VAL(SYSTEM.CARD32, Foreground)) END FG;

PROCEDURE BG(adr: INTEGER);
BEGIN SYSTEM.PUT(adr, SYSTEM.VAL(SYSTEM.CARD32, Background)) END BG;

PROCEDURE PaintRow(y: INTEGER);
VAR
  src, dst, x: INTEGER;
  buf:         BYTE;
  left, width: INTEGER;
BEGIN  ASSERT(Width MOD 8 = 0);
  left  := DirtyLeft DIV 8;
  width := ((DirtyRight + 7) DIV 8 - left) * 8;
  src := SYSTEM.ADR(Bits[y*Stride + left]);   (*start of row in Oberon bitmap*)
  dst := ShmPoolData + (Height - 1 - y) * Width * 4 + left * 32;  (*start of row in Wayland bitmap*)
  x := 0;
  WHILE x < width DO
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
VAR y, wlbuffer: INTEGER;
BEGIN
  (*
  ws("Paint. Dirty: l ");  wi(DirtyLeft);  ws(", r ");  wi(DirtyRight);
  ws(", t ");  wi(DirtyTop);  ws(", b ");  wi(DirtyBottom);  wsn(".");
  *)
  IF ReleasedBuffer # 0 THEN
    wlbuffer := ReleasedBuffer;  ReleasedBuffer := 0
  ELSE
    AllocId(wlbuffer);  WlBuffer1 := WlBuffer2;  WlBuffer2 := wlbuffer
  END;
  SendHdr(WlShmPool, 0(*CreateBuffer*));  S32(wlbuffer);
  S32(0);  S32(Width);  S32(Height);  S32(Width * 4);  S32(1(*xrgb8888*));
  SendHdr(WlSurface, 1(*attach*));  S32(wlbuffer);  S32(0);  S32(0);

  FOR y := DirtyBottom TO DirtyTop - 1 DO PaintRow(y) END;
  SendHdr(WlSurface, 9);  (*9 = damage buffer*)
  S32(0);  S32(Height - DirtyTop);  S32(Width);  S32(DirtyTop - DirtyBottom);

  SendHdr(WlSurface, 6);   (*commit*)
  DirtyBottom := Height;  DirtyTop   := 0;
  DirtyLeft   := Width;   DirtyRight := 0
END PaintWindow;


(* ----------------------------- Event handling ----------------------------- *)

PROCEDURE SkipEvent;
BEGIN ReceiveOut := EventOut + EventSize END SkipEvent;

PROCEDURE UnhandledEvent;
BEGIN
  ws("Unhandled event id ");  wid(EventId);  ws(", opcode ");  wi(EventOp);  wsn(".");
  SkipEvent
END UnhandledEvent;


PROCEDURE HandleOutputEvent;
VAR scale, flags, width, height, refresh: INTEGER;
BEGIN
  IF Trace THEN
    ws("WlOutput event");
    IF    EventOp = 0 (*geometry*)     THEN ws(" geometry");     SkipEvent
    ELSIF EventOp = 1 (*mode*)         THEN ws(" mode");
                                            Rcv32(flags);   Rcv32(width);
                                            Rcv32(height);  Rcv32(refresh);
                                            ws(", flags ");    wi(flags);
                                            ws(", width ");    wi(width);
                                            ws(", height ");   wi(height);
                                            ws(", refresh ");  wi(refresh);
    ELSIF EventOp = 2 (*done*)         THEN ws(" done");         SkipEvent
    ELSIF EventOp = 3 (*scale*)        THEN ws(" scale ");
                                            Rcv32(scale);  wi(scale)
    ELSIF EventOp = 4 (*name*)         THEN ws(" name");         SkipEvent
    ELSIF EventOp = 5 (*description*)  THEN ws(" description");  SkipEvent
    ELSIF EventOp = 6 (*subpixel*)     THEN ws(" subpixel");     SkipEvent
    ELSIF EventOp = 7 (*transform*)    THEN ws(" transform");    SkipEvent
    ELSIF EventOp = 8 (*bitfieldmode*) THEN ws(" bitfieldmode"); SkipEvent
    ELSE SkipEvent
    END;
    wsn(".")
  END;
  SkipEvent
END HandleOutputEvent;

PROCEDURE HandleSurfaceEvent;
VAR output, scale, transform: INTEGER;
BEGIN
  IF Trace THEN
    ws("WlSurface event:");
    IF    EventOp = 0 (*enter*)                      THEN
      ws(" enter, WlOutput ");  Rcv32(output);  wi(output)
    ELSIF EventOp = 1 (*leave*)                      THEN
      ws(" leave, WlOutput ");  Rcv32(output);  wi(output)
    ELSIF EventOp = 2 (*preferred buffer scale*)     THEN
      ws(" preferred buffer scale, factor ");  Rcv32(scale);  wi(scale)
    ELSIF EventOp = 3 (*preferred buffer transform*) THEN
      ws(" preferred buffer transform ");  Rcv32(transform);  wi(transform)
    ELSE SkipEvent
    END;
    wsn(".")
  END;
  SkipEvent
END HandleSurfaceEvent;


PROCEDURE HandlePointerEvent;
VAR
  time, button, state, key, serial, surface, x, y: INTEGER;
BEGIN
  IF EventOp = 0(*enter*) THEN

    Rcv32(serial);  Rcv32(surface);  Rcv32(x);  Rcv32(y);

    SendHdr(WlPointer, 0(*SetCursor*));
    S32(serial);  S32(0);  S32(0);  S32(0);  (*set null pointer surface*)
    FixupHeaderSize;

  ELSIF EventOp = 1(*leave*) THEN

    Rcv32(serial);  Rcv32(surface);

  ELSIF EventOp = 2(*motion*) THEN

    Rcv32(time);
    Rcv32(MouseX);  MouseX := MouseX DIV 256;  (*Wayland returns coordinates in 24.8 fixed*)
    Rcv32(MouseY);  MouseY := MouseY DIV 256;  (*Wayland returns coordinates in 24.8 fixed*)

  ELSIF EventOp = 3(*button*) THEN

    Rcv32(Serial);  Rcv32(time);
    Rcv32(button);  Rcv32(state);
    key := 0;
    IF    button = 273 THEN key := 0  (*right*)
    ELSIF button = 274 THEN key := 1  (*middle*)
    ELSIF button = 272 THEN key := 2  (*left*)
    END;
    IF button # 0 THEN
      IF state = 1 THEN INCL(MouseKeys, key) ELSE EXCL(MouseKeys, key) END
    END;

  ELSE SkipEvent
  END;

  ASSERT(ReceiveOut = EventOut + EventSize)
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
    Rcv32(Serial);  Rcv32(time);  Rcv32(key);  Rcv32(state);
    IF key < 128 THEN
      SYSTEM.GET(KCtoScan + key, scancode);
      IF scancode # 0 THEN
        IF state = 0 THEN AddKey(0F0H) END;  (*keyup*)
        AddKey(scancode)
      END
    END;

    (*Trace control*)
    IF key < 64 THEN
      IF state = 0 THEN EXCL(KeyState, key) ELSE INCL(KeyState, key) END
    END;
    (*56 lalt, 42 lshift, 20 t*)
    IF    KeyState = {56, 42, 20} THEN Trace := TRUE
    ELSIF KeyState = {56,     20} THEN Trace := FALSE
    END
  ELSE SkipEvent
  END
END HandleKeyboardEvent;


PROCEDURE RegisterGlobal(name: ARRAY OF CHAR;  namenum, version: INTEGER;  VAR global: INTEGER);
BEGIN
  AllocId(global);
  SendHdr(WlRegistry, 0(*Bind*));
  S32(namenum);  SendStr(name);  S32(version);  S32(global);
  (*
  ws("reg   ");  wi(namenum);  ws(":");  ws(name);
  ws("@");  wi(version);  ws(", as ");  wi(global);  wsn(".")
  *)
END RegisterGlobal;


PROCEDURE HandleWaylandEvent;
VAR
  namenum:      INTEGER;
  name:         ARRAY 100 OF CHAR;
  version:      INTEGER;
  config:       INTEGER;
  u, id, code:  INTEGER;
  format:       INTEGER;
  serial:       INTEGER;
  capabilities: INTEGER;
  w, h:         INTEGER;
  time:         INTEGER;
BEGIN
  IF (EventId = WlRegistry) & (EventOp = 0) THEN  (*register global*)

    Rcv32(namenum);  GetString(name);  Rcv32(version);
    IF    name = "wl_shm"        THEN RegisterGlobal(name, namenum, version, WlShm)
    ELSIF name = "xdg_wm_base"   THEN RegisterGlobal(name, namenum, version, XdgWmBase)
    ELSIF name = "wl_compositor" THEN RegisterGlobal(name, namenum, version, WlCompositor)
    ELSIF name = "wl_output"     THEN RegisterGlobal(name, namenum, version, WlOutput)
    ELSIF name = "wl_seat"       THEN RegisterGlobal(name, namenum, version, WlSeat);
    (*
    ELSE  ws("unreg ");  wi(namenum);  ws(":");  ws(name);
    ws("@");  wi(version);  wsn(".")
    *)
    END

  ELSIF (EventId = WlRegistry) & (EventOp = 1) THEN  (*remove global*)

    Rcv32(namenum);
    ws("Remove global ");  wi(namenum);  wsn(".");

  ELSIF (EventId = Display) & (EventOp = 0) THEN  (*error*)

    Rcv32(id);  Rcv32(code);  GetString(name);
    ws("Error: target id ");  wi(id);  ws(", code "); wi(code);
    ws(", '");  ws(name);  Fail("'.");

  ELSIF (EventId = Display) & (EventOp = 1) THEN  (*delete id*)

   Rcv32(id);  DeleteId(id);

  ELSIF (EventId = WlSeat) & (EventOp = 0(*capabilities*)) THEN

    Rcv32(capabilities);

    IF 0 IN SYSTEM.VAL(SET, capabilities) THEN  (*pointer*)
      AllocId(WlPointer);  SendHdr(WlSeat, 0(*getpointer*));  S32(WlPointer);
    END;

    IF 1 IN SYSTEM.VAL(SET, capabilities) THEN  (*keyboard*)
      AllocId(WlKeyboard);  SendHdr(WlSeat, 1(*getkeyboard*));  S32(WlKeyboard);
    END;

    IF 2 IN SYSTEM.VAL(SET, capabilities) THEN  (*touch*)
    END;

  ELSIF (EventId = XdgSurface) & (EventOp = 0(*configure surface*)) THEN

    Rcv32(config);
    SendHdr(XdgSurface, 4(*ack configure*));  S32(config);
    PaintWindow;

  ELSIF ((EventId = WlBuffer1) OR (EventId = WlBuffer2))
  &     (EventOp = 0(*Release*)) THEN

    ReleasedBuffer := EventId;
    SendHdr(EventId, 0(*Destroy*));

  ELSIF EventId = SyncCallback THEN

    Rcv32(u);
    Synced := TRUE

  ELSIF (EventId = XdgWmBase) & (EventOp = 0(*ping*)) THEN

    Rcv32(serial);
    SendHdr(XdgWmBase, 3(*pong*));  S32(serial);

  ELSIF (EventId = XdgToplevel) & (EventOp = 1) THEN Shutdown := TRUE

  ELSIF EventId = WlKeyboard  THEN HandleKeyboardEvent
  ELSIF EventId = WlPointer   THEN HandlePointerEvent
  ELSIF EventId = WlOutput    THEN HandleOutputEvent
  ELSIF EventId = WlSurface   THEN HandleSurfaceEvent

  ELSIF (EventId = WlShm)       & (EventOp = 0(*format*))          THEN SkipEvent
  ELSIF (EventId = WlSeat)      & (EventOp = 1(*name*))            THEN SkipEvent
  ELSIF (EventId = XdgToplevel) & (EventOp = 0(*configure*))       THEN SkipEvent
  ELSIF (EventId = XdgToplevel) & (EventOp = 2(*ConfigureBounds*)) THEN SkipEvent
  ELSIF (EventId = XdgToplevel) & (EventOp = 3(*WmCapabilities*))  THEN SkipEvent

  ELSE UnhandledEvent
  END
END HandleWaylandEvent;


PROCEDURE CreateShmPool;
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
  AllocId(WlShmPool);

  req.shm     := WlShm;              req.opcode   := 0;
  req.size    := 16;
  req.id      := WlShmPool;          req.poolsize := ShmPoolSize;
  iovec.base  := SYSTEM.ADR(req);    iovec.len    := SYSTEM.SIZE(request);
  cmsg.fd     := ShmFd;              cmsg.len     := SYSTEM.SIZE(cmessage);
  cmsg.level  := SOLSOCKET;          cmsg.type    := SCMRIGHTS;
  msg.iov     := SYSTEM.ADR(iovec);  msg.iovlen   := 1;
  msg.control := SYSTEM.ADR(cmsg);   msg.ctrllen  := SYSTEM.SIZE(cmessage);
  IF syssendmsg(Socket, SYSTEM.ADR(msg), 0) <= 0 THEN
    Fail("Could not send shm create pool request.");
  END;
  IF Trace THEN DumpRequestBuffer(req, 0, req.size) END
  (*(*ws("Registered global ");  wi(WlShmPool);  wsn(" as WlShmPool.");*)*)
END CreateShmPool;


(* ---------------------- Dirty rectangle accumulation ---------------------- *)

PROCEDURE Dirty*(x, y, w, h: INTEGER);
BEGIN
  ASSERT(h >= 0);
  IF y     < DirtyBottom THEN DirtyBottom := y     END;  (*lowest affected row*)
  IF y + h > DirtyTop    THEN DirtyTop    := y + h END;  (*highest row + 1*)
  IF x     < DirtyLeft   THEN DirtyLeft   := x     END;
  IF x + w > DirtyRight  THEN DirtyRight  := x + w END;
END Dirty;

PROCEDURE Quit*; BEGIN Shutdown := TRUE END Quit;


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
  ELSIF (DirtyBottom < Height) & (ReleasedBuffer # 0) THEN
    res := 1;
    PaintWindow;
    WHILE NextWaylandEventReady() & (ReleasedBuffer = 0) DO
      NextWaylandEvent;  HandleWaylandEvent
    END;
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
  IF Shutdown OR (DirtyBottom < Height) OR PollWaylandEvent(time) THEN END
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
BEGIN SendHdr(XdgToplevel, 13 (*setminimized*));END Minimise;

PROCEDURE MoveWindow*;
BEGIN
  SendHdr(XdgToplevel, 5 (*move*));  S32(WlSeat);  S32(Serial);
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

  Trace := FALSE;

  Socket   := 0;
  SendOut  := 0;  SendHeader  := 0;  ReceiveLen := 0;  ReceiveOut := 0;
  EventOut := 0;  EventId     := 0;  EventOp    := 0;  EventSize  := 0;
  MouseX   := 0;  MouseY      := 0;  MouseKeys  := {};
  ShmFd    := 0;  ShmPoolData := 0;

  LatestId      := 1;  DeletedId   := 0;
  Display       := 1;  WlRegistry  := 0;
  WlBuffer1     := 0;  WlBuffer2   := 0;
  WlShmPool     := 0;  XdgToplevel := 0;
  XdgSurface    := 0;  WlSurface   := 0;
  WlPointer     := 0;  WlKeyboard  := 0;

  FrameCallback := 0;  SyncCallback := 0;


  Serial      := 0;      Shutdown       := FALSE;
  Synced      := FALSE;  ReleasedBuffer := 0;
  MouseX      := 0;      MouseY         := 0;
  MouseKeys   := {};     KeyFull        := FALSE;
  KeyIn       := 0;      KeyOut         := 0;
  DirtyBottom := 0;      DirtyTop       := Height;

  BitmapAddress := SYSTEM.ADR(Bits);
  H.ZeroFill(Bits);

  Connect;

  CreateSharedMemoryFile;


  (*
    Wayland protocol request & event flow

    Initialisation

      R  GetRegistry & Sync
      E  WlRegistry.Global ... - defines globals
         WlCallback.Done
      R  WlRegistry.Bind ... - register wanted globals
         WlCompositor.CreateSurface
         XdgWmBase.GetXdgSurface
         XdgSurface.GetToplevel
         XdgToplevel.SetTitle
         WlSurface.Commit
         WlShm.CreatePool

    Main loop starts driven only by Wayland, then allows
    Oberon to make updates.

    On XdgSurface.Configure event, produce a new frame:
      E  XdgSurface.Configure
      R  XdgSurface.AckConfigure
         WlShmPool.CreateBuffer
         WlSurface.Attach
         <Oberon updates bitmap if required>
         WlSurface.Commit

    Wayland will track two buffers, though we are assigning the
    same pool to each.

    From this point, Wayland will release the buffers
    alternately and we simply reuse whichever buffer Wayland
    just released:
      E  WlBuffer.Release
      R  WlBuffer.Destroy
      E  WLDisplay.DeleteId
      ...
      ...  Oberon could prepare new frame
      ...  Or Wayland request one with XdgSurface.Configure event
      ...
      R  WlShmPool.CreateBuffer  -- Use buffer just deleted by Waylanad
      R  WlSurface.Attach
         <Oberon updates bitmap if required>
      R  WlSurface.Commit

    Buffer id management:
      As well as LatestId, keep a single DeletedId, and use that if
      available before incrementing LatestId.

    Additionally respond to XdgWmBase.Ping with XdgWmBase.Pong.

    So, overall the Wayland initiated update sequence is
      E  XdgSurface.Configure
      R  XdgSurface.AckConfigure
      R  WlShmPool.CreateBuffer
      R  WlSurface.Attach
         <Oberon updates bitmap if required>
      R  WlSurface.Commit

    And the Oberon initiated sequnce is
      E  WlBuffer.Release
      R  WlBuffer.Destroy
      E  WLDisplay.DeleteId
      R  WlShmPool.CreateBuffer
      R  WlSurface.Attach
         <Oberon updates bitmap>
      R  WlSurface.Commit
  *)

  (*Trigger registry load*)
  AllocId(WlRegistry);    SendHdr(Display, 1(*GetRegistry*));  S32(WlRegistry);
  AllocId(SyncCallback);  SendHdr(Display, 0(*Sync*));         S32(SyncCallback);

  (*Process events until registration complete*)
  WHILE NextWaylandEventReady() OR ~Synced DO
    NextWaylandEvent;  HandleWaylandEvent
  END;
  Synced := FALSE;

  AllocId(WlSurface);    SendHdr(WlCompositor, 0(*CreateSurface*));  S32(WlSurface);
  AllocId(XdgSurface);   SendHdr(XdgWmBase,    2(*GetXdgSurface*));  S32(XdgSurface);  S32(WlSurface);
  AllocId(XdgToplevel);  SendHdr(XdgSurface,   1(*GetToplevel*));    S32(XdgToplevel);
  SendHdr(XdgToplevel, 2 (*set title*));  SendStr("Oberon");
  SendHdr(WlSurface, 6(*Commit*));

  CreateShmPool;

  (*Run until wayland ready for Oberon to make changes*)
  WHILE (ReleasedBuffer = 0) DO NextWaylandEvent;  HandleWaylandEvent END;

END Gui.

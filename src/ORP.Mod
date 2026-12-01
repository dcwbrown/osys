MODULE ORP;  (*N. Wirth 1.7.97 / 8.3.2020  Oberon compiler for RISC in Oberon-07*)

IMPORT SYSTEM, H := Host, Kernel, Files, Modules, Texts, ORS, ORB, X64, l := Listing, ORG;

  (*Author: Niklaus Wirth, 2014.
    Parser of Oberon-RISC compiler. Uses Scanner ORS to obtain symbols (tokens),
    ORB for definition of data structures and for handling import and export, and
    ORG to produce binary code. ORP performs type checking and data allocation.
    Parser is target-independent, except for part of the handling of allocations.*)

TYPE PtrBase = POINTER TO PtrBaseDesc;
  PtrBaseDesc = RECORD  (*list of names of pointer base types*)
    name: ORS.Ident; type: ORB.Type; next: PtrBase
  END;

VAR sym:       INTEGER;    (* last symbol read *)
  dc:          LONGINT;    (* data counter *)
  level:       INTEGER;
  newSF:       BOOLEAN;    (* option flag *)
  expression:  PROCEDURE(VAR x: X64.Item);  (* to avoid forward reference *)
  Type:        PROCEDURE(VAR type: ORB.Type);
  FormalType:  PROCEDURE(VAR typ: ORB.Type;  dim: INTEGER);
  modid:       ORS.Ident;
  pbsList:     PtrBase;    (* list of names of pointer base types *)
  dummy:       ORB.Object;
  W:           Texts.Writer;
  Tr:          l.Buffer;

PROCEDURE Check(s: INTEGER;  msg: ARRAY OF CHAR);
BEGIN
  IF sym = s THEN ORS.Get(sym) ELSE ORS.Mark(msg) END
END Check;

PROCEDURE qualident(VAR obj: ORB.Object);
BEGIN obj := ORB.thisObj();  ORS.Get(sym);
  IF obj = NIL THEN ORS.Mark("undef");  obj := dummy END;
  IF (sym = ORS.period) & (obj.class = ORB.Mod) THEN
    ORS.Get(sym);
    IF sym = ORS.ident THEN obj := ORB.thisimport(obj);  ORS.Get(sym);
      IF obj = NIL THEN ORS.Mark("undef");  obj := dummy END
    ELSE ORS.Mark("identifier expected");  obj := dummy
    END
  END
END qualident;

PROCEDURE CheckBool(VAR x: X64.Item);
BEGIN
  IF x.type.form # ORB.Bool THEN ORS.Mark("not Boolean");  x.type := ORB.boolType END
END CheckBool;

PROCEDURE CheckInt(VAR x: X64.Item);
BEGIN
  IF x.type.form # ORB.Int64 THEN ORS.Mark("not Integer");  x.type := ORB.intType END
END CheckInt;

PROCEDURE CheckReal(VAR x: X64.Item);
BEGIN
  IF x.type.form # ORB.Real THEN ORS.Mark("not Real");  x.type := ORB.realType END
END CheckReal;

PROCEDURE CheckSet(VAR x: X64.Item);
BEGIN
  IF x.type.form # ORB.Set THEN ORS.Mark("not Set");  x.type := ORB.setType END
END CheckSet;

PROCEDURE CheckSetVal(VAR x: X64.Item);
BEGIN
  IF x.type.form # ORB.Int64 THEN
    ORS.Mark("not Int");  x.type := ORB.setType
  ELSIF x.extclass = ORB.Const THEN
    IF (x.n < 0) OR (x.n >= 64) THEN ORS.Mark("invalid set") END
  END
END CheckSetVal;

PROCEDURE CheckConst(VAR x: X64.Item);
BEGIN
  IF ~((x.extclass = ORB.Const) OR (x.type.form IN {ORB.Proc, ORB.String})) THEN
    ORS.Mark("not a constant");  ORG.MakeConstItem(x, ORB.intType, 0);
  END
END CheckConst;

PROCEDURE CheckReadOnly(VAR x: X64.Item);
BEGIN
  IF x.readonly THEN ORS.Mark("read-only") END
END CheckReadOnly;

PROCEDURE CheckExport(VAR expo: BOOLEAN);
BEGIN
  IF sym = ORS.times THEN
    expo := TRUE;  ORS.Get(sym);
      IF level # 0 THEN ORS.Mark("remove asterisk") END
  ELSE expo := FALSE
  END
END CheckExport;

PROCEDURE CheckHosted(VAR hosted: BYTE; allowed: SET);
BEGIN
  hosted := ORB.Nohost;
  IF ~ORB.SystemImported() THEN allowed := {} END;
  IF sym IN {ORS.rdiv, ORS.bslash, ORS.neq, ORS.minus} THEN
    IF    sym = ORS.rdiv   THEN hosted := ORB.LinABI
    ELSIF sym = ORS.neq    THEN hosted := ORB.Syscall
    ELSIF sym = ORS.bslash THEN hosted := ORB.WinABI
    ELSE                        hosted := ORB.Nogc
    END;
    ORS.Get(sym);
    IF ~(hosted IN allowed) THEN
      IF    hosted = ORB.WinABI  THEN ORS.Mark("'\' Windows procedure mark not allowed here")
      ELSIF hosted = ORB.LinABI  THEN ORS.Mark("'/' Linux procedure mark not allowed here")
      ELSIF hosted = ORB.Syscall THEN ORS.Mark("'#' Linux syscall procedure mark not allowed here")
      ELSE                            ORS.Mark("'-' No-garbage-collection mark not allowed here")
      END
    END;
    IF ~ORB.SystemImported() THEN ORS.Mark("Mark requires importing SYSTEM.") END
  END
END CheckHosted;


PROCEDURE dbgtype(t: ORB.Type);
BEGIN
  (*l.h(ORD(t), Tr); l.s("H/", Tr);*)
  IF t = NIL           THEN l.s("NIL", Tr)
  ELSIF t.typobj = NIL THEN l.s(".NIL", Tr)
  ELSE l.s(t.typobj.name, Tr)
  END
END dbgtype;


PROCEDURE IsExtension(t0, t1: ORB.Type): BOOLEAN;
BEGIN (*t1 is an extension of t0*)
  RETURN (t0 = t1) OR (t1 # NIL) & IsExtension(t0, t1.base)
END IsExtension;

(* expressions *)

PROCEDURE TypeTest(VAR x: X64.Item;  T: ORB.Type;  guard: BOOLEAN);
VAR xt: ORB.Type;
BEGIN xt := x.type;
  IF (T.form = xt.form )
   & (   (T.form = ORB.Pointer)
      OR (T.form = ORB.Record) & (X64.Mode(x) = X64.Strucp)) THEN
    WHILE (xt # T) & (xt # NIL) DO xt := xt.base END;
    IF xt # T THEN xt := x.type;
      IF xt.form = ORB.Pointer THEN
        IF IsExtension(xt.base, T.base) THEN ORG.TypeTest(x, T.base, FALSE, guard); x.type := T
        ELSE ORS.Mark("not an extension")
        END
      ELSIF (xt.form = ORB.Record) & (X64.Mode(x) = X64.Strucp) THEN
        IF IsExtension(xt, T) THEN ORG.TypeTest(x, T, TRUE, guard);  x.type := T
        ELSE ORS.Mark("not an extension")
        END
      ELSE ORS.Mark("incompatible types")
      END
    ELSIF ~guard THEN ORG.TypeTest(x, NIL, FALSE, FALSE)
    END
  ELSE ORS.Mark("type mismatch")
  END;
  IF ~guard THEN x.type := ORB.boolType END
END TypeTest;

PROCEDURE selector(VAR x: X64.Item);
VAR y: X64.Item;  obj: ORB.Object;
BEGIN
  WHILE (sym = ORS.lbrak) OR (sym = ORS.period) OR (sym = ORS.arrow)
     OR (sym = ORS.lparen) & (x.type.form IN {ORB.Record, ORB.Pointer}) DO
    IF sym = ORS.lbrak THEN
      REPEAT ORS.Get(sym);  expression(y);
        IF x.type.form = ORB.Array THEN
          CheckInt(y);  ORG.Index(x, y);  x.type := x.type.base
        ELSE ORS.Mark("not an array")
        END
      UNTIL sym # ORS.comma;
      Check(ORS.rbrak, "no ]")
    ELSIF sym = ORS.period THEN ORS.Get(sym);
      IF sym = ORS.ident THEN
        IF x.type.form = ORB.Pointer THEN ORG.DeRef(x);  x.type := x.type.base END;
        IF x.type.form = ORB.Record THEN
          obj := ORB.thisfield(x.type);  ORS.Get(sym);
          IF obj # NIL THEN ORG.Field(x, obj);  x.type := obj.type
          ELSE ORS.Mark("undef")
          END
        ELSE ORS.Mark("not a record")
        END
      ELSE ORS.Mark("ident?")
      END
    ELSIF sym = ORS.arrow THEN
      ORS.Get(sym);
      IF x.type.form = ORB.Pointer THEN ORG.DeRef(x);  x.type := x.type.base
      ELSE ORS.Mark("not a pointer")
      END
    ELSIF (sym = ORS.lparen) & (x.type.form IN {ORB.Record, ORB.Pointer}) THEN (*type guard*)
      ORS.Get(sym);
      IF sym = ORS.ident THEN
        qualident(obj);
        IF obj.class = ORB.Typ THEN TypeTest(x, obj.type, TRUE)
        ELSE ORS.Mark("guard type expected")
        END
      ELSE ORS.Mark("not an identifier")
      END;
      Check(ORS.rparen, " ) missing")
    END
  END
END selector;

PROCEDURE EqualSignatures(t0, t1: ORB.Type): BOOLEAN;
VAR p0, p1: ORB.Object;  com: BOOLEAN;
BEGIN com := TRUE;
  IF (t0.base = t1.base) & (t0.nofpar = t1.nofpar) THEN
    p0 := t0.dsc;  p1 := t1.dsc;
    WHILE p0 # NIL DO
      IF (p0.class = p1.class) & (p0.rdo = p1.rdo) &
        ((p0.type = p1.type) OR
        (p0.type.form = ORB.Array) & (p1.type.form = ORB.Array) & (p0.type.len = p1.type.len) & (p0.type.base = p1.type.base) OR
        (p0.type.form = ORB.Proc) & (p1.type.form = ORB.Proc) & EqualSignatures(p0.type, p1.type))
      THEN p0 := p0.next;  p1 := p1.next
      ELSE p0 := NIL;  com := FALSE
      END
    END
  ELSE com := FALSE
  END;
  RETURN com
END EqualSignatures;

PROCEDURE CompTypes(t0, t1: ORB.Type;  varpar: BOOLEAN): BOOLEAN;
BEGIN (*check for assignment compatibility*)
  RETURN (t0 = t1)    (*openarray assignment disallowed in ORG*)
    OR (t0.form = ORB.Array) & (t1.form = ORB.Array) & (t0.base =  t1.base) & (t0.len = t1.len)
    OR (t0.form = ORB.Record) & (t1.form = ORB.Record)  & IsExtension(t0, t1)
    OR ~varpar &
      ((t0.form = ORB.Pointer) & (t1.form = ORB.Pointer)  & IsExtension(t0.base, t1.base)
      OR (t0.form = ORB.Proc) & (t1.form = ORB.Proc) & EqualSignatures(t0, t1)
      OR (t0.form IN {ORB.Pointer, ORB.Proc}) & (t1.form = ORB.NilTyp))
      OR (t0.form = ORB.Int64) & (t1.form = ORB.Int64)  (* All int types are value compatible *)
END CompTypes;

PROCEDURE Parameter(par: ORB.Object;  hosted: BYTE;  n: INTEGER);
VAR x: X64.Item;  varpar: BOOLEAN;
BEGIN
  IF ORS.ListCodegen THEN l.StartRightCol; l.s("Parameter: ", Tr); l.Object(par, Tr); l.sn(".", Tr) END;
  expression(x);
  IF par # NIL THEN
    varpar := par.class = ORB.Par;
    IF CompTypes(par.type, x.type, varpar) THEN
      IF ~varpar THEN
        ORG.ValueParam(x, hosted, n)
      ELSE (*par.class = Par*)
        IF ~par.rdo THEN CheckReadOnly(x) END;
        ORG.VarParam(x, par.type, hosted)
      END
    ELSIF (x.type.form = ORB.Array)     & (par.type.form = ORB.Array)
        & (x.type.base = par.type.base) & (par.type.len < 0) THEN
      IF ~par.rdo THEN CheckReadOnly(x) END;
      ORG.OpenArrayParam(x, hosted)
    ELSIF (x.type.form = ORB.String) & varpar & par.rdo
        & (par.type.form = ORB.Array) & (par.type.base.form = ORB.Char)
        & (par.type.len < 0) THEN
      ORG.StringParam(x, hosted)
    ELSIF ~varpar & (par.type.form = ORB.Int64) & (x.type.form = ORB.Int64) THEN
      ORG.ValueParam(x, hosted, n)  (* BYTE/INTEGER interop *)
    ELSIF (x.type.form = ORB.String) & (x.n = 2)
        & (par.class = ORB.Var) & (par.type.form = ORB.Char) THEN
      ASSERT(X64.Mode(x) = X64.String);
      ORG.StrToChar(x);  ORG.ValueParam(x, hosted, n)
    ELSIF (par.type.form = ORB.Array) & (par.type.base = ORB.byteType) & (par.type.len < 0) THEN
      IF ~par.rdo THEN CheckReadOnly(x) END;
      ORG.ArrayOfByteParam(x, hosted)  (* Can pass anything to a dynamic array of byte *)
    ELSE ORS.Mark("incompatible parameters");
      l.n(Tr);
      l.s("par.type ", Tr);           dbgtype(par.type);
      l.s(", par.type.base ", Tr);    dbgtype(par.type.base);  l.n(Tr);
      l.s("x.type   ", Tr);           dbgtype(x.type);
      l.s(", x.type.base   ", Tr);    dbgtype(x.type.base);   l.n(Tr);
      l.s("IsExtension(par.type.base, x.type.base) ", Tr);
      IF IsExtension(par.type.base, x.type.base) THEN l.s("TRUE", Tr) ELSE l.s("FALSE", Tr) END;
      l.n(Tr);
    END
  END
END Parameter;

PROCEDURE ParamList(VAR x: X64.Item);
VAR n: INTEGER;  par: ORB.Object;
BEGIN par := x.type.dsc;  n := 0;
  IF sym # ORS.rparen THEN
    Parameter(par, x.type.hosted, n);  n := 1;
    WHILE sym <= ORS.comma DO
      Check(ORS.comma, "comma?");
      IF par # NIL THEN par := par.next END;
      Parameter(par, x.type.hosted, n);  INC(n)
    END;
    Check(ORS.rparen, ") missing")
  ELSE ORS.Get(sym);
  END;
  IF n < x.type.nofpar THEN ORS.Mark("too few params")
  ELSIF n > x.type.nofpar THEN ORS.Mark("too many params")
  END
END ParamList;

PROCEDURE StandFunc(VAR x: X64.Item;  fct: LONGINT;  restyp: ORB.Type);
VAR y: X64.Item;  n, npar: LONGINT;
BEGIN Check(ORS.lparen, "no (");
  npar := fct MOD 10;  fct := fct DIV 10;  expression(x);  n := 1;
  WHILE sym = ORS.comma DO ORS.Get(sym);  expression(y);  INC(n) END;
  Check(ORS.rparen, "no )");
  IF n = npar THEN
    IF fct = 0 THEN (*ABS*)
      IF x.type.form IN {ORB.Int64, ORB.Real} THEN ORG.Abs(x);  restyp := x.type ELSE ORS.Mark("bad type") END
    ELSIF fct = 1 THEN (*ODD*) CheckInt(x);  ORG.Odd(x)
    ELSIF fct = 2 THEN (*FLOOR*) CheckReal(x);  ORG.Floor(x)
    ELSIF fct = 3 THEN (*FLT*) CheckInt(x);  ORG.Float(x)
    ELSIF fct = 4 THEN (*ORD*)
      IF x.type.form <= ORB.Proc THEN ORG.Ord(x)
      ELSIF (x.type.form = ORB.String) & (x.n = 2) THEN ASSERT(X64.Mode(x) = X64.String); ORG.StrToChar(x)
      ELSE ORS.Mark("bad type")
      END
    ELSIF fct = 5 THEN (*CHR*) CheckInt(x);  ORG.Ord(x)
    ELSIF fct = 6 THEN (*LEN*)
        IF x.type.form = ORB.Array THEN ORG.Len(x) ELSE ORS.Mark("not an array") END
    ELSIF fct IN {7, 8, 9} THEN (*LSL, ASR, ROR*) CheckInt(y);
      IF x.type.form IN {ORB.Int64, ORB.Set} THEN ORG.Shift(fct-7, x, y);  restyp := x.type ELSE ORS.Mark("bad type") END
    ELSIF fct = 11 THEN (*ADC*) ORG.ADC(x, y)
    ELSIF fct = 12 THEN (*SBC*) ORG.SBC(x, y)
    ELSIF fct = 13 THEN (*UML*) ORG.UML(x, y)
    ELSIF fct = 14 THEN (*BIT*) CheckInt(x);  CheckInt(y);  ORG.Bit(x, y)
    ELSIF fct = 15 THEN (*REG*) CheckConst(x);  CheckInt(x);  ORG.REG(x)
    ELSIF fct = 16 THEN (*VAL*)
      IF (x.extclass = ORB.Typ) & (x.type.size <= y.type.size) THEN restyp := x.type;  x := y
      ELSE ORS.Mark("casting not allowed")
      END
    ELSIF fct = 17 THEN (*ADR*) ORG.Adr(x)
    ELSIF fct = 18 THEN (*SIZE*)
      IF x.extclass = ORB.Typ THEN ORG.MakeConstItem(x, ORB.intType, x.type.size)
      ELSE ORS.Mark("must be a type")
      END
    ELSIF fct = 19 THEN (*COND*) CheckConst(x);  CheckInt(x);  ORG.COND(x)
    END;
    x.type := restyp
  ELSE ORS.Mark("wrong nof params")
  END
END StandFunc;

PROCEDURE element(VAR x: X64.Item);
VAR y: X64.Item;
BEGIN expression(x);  CheckSetVal(x);
  IF sym = ORS.upto THEN ORS.Get(sym);  expression(y);  CheckSetVal(y);  ORG.Set(x, y)
  ELSE ORG.Singleton(x)
  END;
  x.type := ORB.setType
END element;

PROCEDURE set(VAR x: X64.Item);
VAR y: X64.Item;
BEGIN
  IF sym >= ORS.if THEN
    IF sym # ORS.rbrace THEN ORS.Mark(" } missing") END;
    ORG.MakeConstItem(x, ORB.setType, 0) (*empty set*)
  ELSE element(x);
    WHILE (sym < ORS.rparen) OR (sym > ORS.rbrace) DO
      IF sym = ORS.comma THEN ORS.Get(sym)
      ELSIF sym # ORS.rbrace THEN ORS.Mark("missing comma")
      END;
      element(y);  ORG.SetOp(ORS.plus, x, y)
    END
  END
END set;

PROCEDURE factor(VAR x: X64.Item);
VAR obj: ORB.Object;  saved: SET;
BEGIN (*sync*)
  IF (sym < ORS.char) OR (sym > ORS.ident) THEN
    ORS.Mark("expression expected");
    l.s(": sym = ", Tr); l.i(sym, Tr); l.sn(".", Tr);
    REPEAT ORS.Get(sym) UNTIL (sym >= ORS.char) & (sym <= ORS.for) OR (sym >= ORS.then)
  END;
  IF sym = ORS.ident THEN
    qualident(obj);
    IF obj.class = ORB.SFunc THEN StandFunc(x, obj.val, obj.type)
    ELSE ORG.MakeItem(x, obj, level);  selector(x);
      IF sym = ORS.lparen THEN
        ORS.Get(sym);
        IF (x.type.form = ORB.Proc) & (x.type.base.form # ORB.NoTyp) THEN
          ORG.PrepCall(x, saved);
          ParamList(x);
          ORG.Call(x, saved);
          x.type := x.type.base
        ELSE ORS.Mark("not a function");  ParamList(x)
        END
      END
    END
  ELSIF sym = ORS.int    THEN ORG.MakeConstItem (x, ORB.intType,  ORS.ival); ORS.Get(sym)
  ELSIF sym = ORS.char   THEN ORG.MakeConstItem (x, ORB.charType, ORS.ival); ORS.Get(sym)
  ELSIF sym = ORS.nil    THEN ORG.MakeConstItem (x, ORB.nilType,  0);        ORS.Get(sym)
  ELSIF sym = ORS.false  THEN ORG.MakeConstItem (x, ORB.boolType, 0);        ORS.Get(sym);
  ELSIF sym = ORS.true   THEN ORG.MakeConstItem (x, ORB.boolType, 1);        ORS.Get(sym);
  ELSIF sym = ORS.real   THEN ORG.MakeRealItem  (x, ORS.rval);               ORS.Get(sym)
  ELSIF sym = ORS.string THEN ORG.MakeStringItem(x, ORS.slen);               ORS.Get(sym)
  ELSIF sym = ORS.lparen THEN ORS.Get(sym);  expression(x);  Check(ORS.rparen, "no )")
  ELSIF sym = ORS.lbrace THEN ORS.Get(sym);  set(x);         Check(ORS.rbrace, "no }")
  ELSIF sym = ORS.not    THEN ORS.Get(sym);  factor(x);  CheckBool(x);  ORG.Not(x)
  ELSE ORS.Mark("not a factor");  ORG.MakeConstItem(x, ORB.intType, 0)
  END
END factor;

PROCEDURE term(VAR x: X64.Item);
VAR y: X64.Item;  op, f: INTEGER;
BEGIN factor(x); f := x.type.form;
  WHILE (sym >= ORS.times) & (sym <= ORS.and) DO
    op := sym;  ORS.Get(sym);
    IF op = ORS.times THEN
      IF    f = ORB.Int64 THEN factor(y);  CheckInt(y);  ORG.MulOp(x, y)
      ELSIF f = ORB.Real  THEN factor(y);  CheckReal(y); ORG.RealOp(op, x, y)
      ELSIF f = ORB.Set   THEN factor(y);  CheckSet(y);  ORG.SetOp(op, x, y)
      ELSE ORS.Mark("bad type")
      END
    ELSIF (op = ORS.div) OR (op = ORS.mod) THEN
      CheckInt(x);  factor(y);  CheckInt(y);  ORG.DivOp(op, x, y)
    ELSIF op = ORS.rdiv THEN
      IF    f = ORB.Real THEN factor(y);  CheckReal(y);  ORG.RealOp(op, x, y)
      ELSIF f = ORB.Set  THEN factor(y);  CheckSet(y);  ORG.SetOp(op, x, y)
      ELSE ORS.Mark("bad type")
      END
    ELSE (*op = and*) CheckBool(x);  ORG.And1(x);  factor(y);  CheckBool(y);  ORG.And2(x, y)
    END
  END
END term;

PROCEDURE SimpleExpression(VAR x: X64.Item);
VAR y: X64.Item;  op: INTEGER;
BEGIN
  IF sym = ORS.minus THEN ORS.Get(sym); term(x);
    IF x.type.form IN {ORB.Int64, ORB.Real, ORB.Set} THEN ORG.Neg(x) ELSE CheckInt(x) END
  ELSIF sym = ORS.plus THEN ORS.Get(sym); term(x);
  ELSE term(x)
  END;
  WHILE (sym >= ORS.plus) & (sym <= ORS.or) DO
    op := sym;  ORS.Get(sym);
    IF op = ORS.or THEN CheckBool(x);  ORG.Or1(x);  term(y);  CheckBool(y);  ORG.Or2(x, y)
    ELSIF x.type.form = ORB.Int64 THEN term(y);  CheckInt(y);  ORG.AddOp(op, x, y)
    ELSIF x.type.form = ORB.Real THEN term(y);  CheckReal(y);  ORG.RealOp(op, x, y)
    ELSE CheckSet(x);  term(y);  CheckSet(y);  ORG.SetOp(op, x, y)
    END
  END
END SimpleExpression;

PROCEDURE expression0(VAR x: X64.Item);
VAR y: X64.Item;  obj: ORB.Object;  rel, xf, yf: INTEGER;
BEGIN SimpleExpression(x);
  IF (sym >= ORS.eql) & (sym <= ORS.geq) THEN
    rel := sym;  ORS.Get(sym);  SimpleExpression(y);  xf := x.type.form;  yf := y.type.form;
    IF x.type = y.type THEN
      IF (xf IN {ORB.Char, ORB.Int64}) THEN ORG.IntRelation(rel, x, y)
      ELSIF xf = ORB.Real THEN ORG.RealRelation(rel, x, y)
      ELSIF (xf IN {ORB.Set, ORB.Pointer, ORB.Proc, ORB.NilTyp, ORB.Bool}) THEN
        IF rel <= ORS.neq THEN ORG.IntRelation(rel, x, y) ELSE ORS.Mark("only = or #") END
      ELSIF (xf = ORB.Array) & (x.type.base.form = ORB.Char) OR (xf = ORB.String) THEN
        ORG.StringRelation(rel, x, y)
      ELSE ORS.Mark("illegal comparison")
      END
    ELSIF (xf IN {ORB.Pointer, ORB.Proc}) & (yf = ORB.NilTyp)
        OR (yf IN {ORB.Pointer, ORB.Proc}) & (xf = ORB.NilTyp) THEN
      IF rel <= ORS.neq THEN ORG.IntRelation(rel, x,  y) ELSE ORS.Mark("only = or #") END
    ELSIF (xf = ORB.Pointer) & (yf = ORB.Pointer) &
        (IsExtension(x.type.base, y.type.base) OR IsExtension(y.type.base, x.type.base))
        OR (xf = ORB.Proc) & (yf = ORB.Proc) & EqualSignatures(x.type, y.type) THEN
      IF rel <= ORS.neq THEN ORG.IntRelation(rel,  x, y) ELSE ORS.Mark("only = or #") END
    ELSIF (xf = ORB.Array) & (x.type.base.form = ORB.Char) &
          ((yf = ORB.String) OR (yf = ORB.Array) & (y.type.base.form = ORB.Char))
        OR (yf = ORB.Array) & (y.type.base.form = ORB.Char) & (xf = ORB.String) THEN
      ORG.StringRelation(rel, x, y)
    ELSIF (xf = ORB.Char) & (yf = ORB.String) & (y.n = 2) THEN ASSERT(X64.Mode(y) = X64.String);
      ORG.StrToChar(y);  ORG.IntRelation(rel, x, y)
    ELSIF (yf = ORB.Char) & (xf = ORB.String) & (x.n = 2) THEN ASSERT(X64.Mode(x) = X64.String);
      ORG.StrToChar(x);  ORG.IntRelation(rel, x, y)
    ELSIF (xf = ORB.Int64) & (yf = ORB.Int64) THEN ORG.IntRelation(rel,  x, y)  (*BYTE*)
    ELSE ORS.Mark("illegal comparison")
    END;
    x.type := ORB.boolType
  ELSIF sym = ORS.in THEN
    ORS.Get(sym);  CheckInt(x);  SimpleExpression(y);  CheckSet(y);  ORG.In(x, y) ;
    x.type := ORB.boolType
  ELSIF sym = ORS.is THEN
    ORS.Get(sym);  qualident(obj);  TypeTest(x, obj.type, FALSE) ;
    x.type := ORB.boolType
  END
END expression0;

(* statements *)

PROCEDURE StandProc(pno: LONGINT);
VAR nap, npar: LONGINT;  (*nof actual/formal parameters*)
    x, y, z: X64.Item;
BEGIN Check(ORS.lparen, "no (");
  npar := pno MOD 10;  pno := pno DIV 10;  expression(x);  nap := 1;
  IF sym = ORS.comma THEN
    ORS.Get(sym);  expression(y);  nap := 2;  z.type := ORB.noType;
    WHILE sym = ORS.comma DO ORS.Get(sym);  expression(z);  INC(nap) END
  ELSE y.type := ORB.noType
  END;
  Check(ORS.rparen, "no )");
  IF (npar = nap) OR (pno IN {0, 1}) THEN
    IF pno IN {0, 1} THEN (*INC, DEC*)
      CheckInt(x);  CheckReadOnly(x);
      IF y.type # ORB.noType THEN CheckInt(y) END;
      ORG.Increment(pno, x, y)
    ELSIF pno IN {2, 3} THEN (*INCL, EXCL*)
      CheckSet(x);  CheckReadOnly(x);  CheckInt(y);  ORG.Include(pno-2, x, y)
    ELSIF pno = 4 THEN CheckBool(x);  ORG.Assert(x)
    ELSIF pno = 5 THEN(*NEW*) CheckReadOnly(x);
       IF (x.type.form = ORB.Pointer) & (x.type.base.form = ORB.Record) THEN ORG.New(x)
       ELSE ORS.Mark("not a pointer to record")
       END
    ELSIF pno = 6 THEN CheckReal(x);  CheckInt(y);  CheckReadOnly(x);  ORG.Pack(x, y)
    ELSIF pno = 7 THEN CheckReal(x);  CheckInt(y);  CheckReadOnly(x);  ORG.Unpk(x, y)
    ELSIF pno = 8 THEN
      IF x.type.form <= ORB.Set THEN ORG.Led(x) ELSE ORS.Mark("bad type") END
    ELSIF pno = 10 THEN CheckInt(x);  ORG.Get(x, y)
    ELSIF pno = 11 THEN CheckInt(x);  ORG.Put(x, y)
    ELSIF pno = 12 THEN CheckInt(x);  CheckInt(y);  CheckInt(z);  ORG.Copy(x, y, z)
    ELSIF pno = 13 THEN CheckConst(x);  CheckInt(x);  ORG.LDPSR(x)
    ELSIF pno = 14 THEN CheckInt(x);  ORG.LDREG(x, y)
    END
  ELSE ORS.Mark("wrong nof parameters")
  END
END StandProc;

PROCEDURE StatSequence(ann: ORG.BodyAnnotation);
VAR obj:        ORB.Object;
    orgtype:    ORB.Type;  (*original type of case var*)
    x, y, z, w: X64.Item;
    L0, L1:     INTEGER;
    saved:      SET;

  PROCEDURE TypeCase(obj: ORB.Object;  VAR x: X64.Item;  ann: ORG.BodyAnnotation);
    VAR typobj: ORB.Object;
  BEGIN
    IF sym = ORS.ident THEN
      qualident(typobj);  ORG.MakeItem(x, obj, level);
      IF typobj.class # ORB.Typ THEN ORS.Mark("not a type") END;
      TypeTest(x, typobj.type, FALSE); obj.type := typobj.type;
      ORG.CFJump(x);  Check(ORS.colon, ": expected");  StatSequence(ann)
    ELSE ORG.CFJump(x);  ORS.Mark("type id expected")
    END
   END TypeCase;

  PROCEDURE SkipCase(ann: ORG.BodyAnnotation);
  BEGIN
    WHILE sym # ORS.colon DO ORS.Get(sym) END;
    ORS.Get(sym);  StatSequence(ann)
  END SkipCase;

BEGIN (* StatSequence *)
  REPEAT (*sync*) obj := NIL;
    IF ~((sym >= ORS.ident)  & (sym <= ORS.for) OR (sym >= ORS.semicolon)) THEN
      ORS.Mark("statement expected");
      REPEAT ORS.Get(sym) UNTIL (sym >= ORS.ident)
    END;
    ORG.AddLineAnnotation(ann);
    IF sym = ORS.ident THEN
      qualident(obj);  ORG.MakeItem(x, obj, level);
      IF x.extclass = ORB.SProc THEN StandProc(obj.val)
      ELSE selector(x);
        IF sym = ORS.becomes THEN (*assignment*)
          ORS.Get(sym);  CheckReadOnly(x);  expression(y);
          IF CompTypes(x.type, y.type, FALSE) THEN
            IF (x.type.form <= ORB.Pointer) OR (x.type.form = ORB.Proc) THEN ORG.Store(x, y)
            ELSE ORG.StoreStruct(x, y)
            END
          ELSIF (x.type.form = ORB.Array) & (y.type.form = ORB.Array) & (x.type.base = y.type.base) & (y.type.len < 0) THEN
            ORG.StoreStruct(x, y)
          ELSIF (x.type.form = ORB.Array) & (x.type.base.form = ORB.Char) & (y.type.form = ORB.String) THEN
            ORG.CopyString(x, y)
          ELSIF (x.type.form = ORB.Int64) & (y.type.form = ORB.Int64) THEN ORG.Store(x, y)  (*BYTE*)
          ELSIF (x.type.form = ORB.Char) & (y.type.form = ORB.String) & (y.n = 2) THEN ASSERT(X64.Mode(y) = X64.String);
            ORG.StrToChar(y);  ORG.Store(x, y)
          ELSE
            (*
            l.s("StatSequence - illegal assignment: x.type ", Tr); l.Type(x.type, Tr);
            l.s(", y.type ", Tr);      l.Type(y.type, Tr);                    l.n(Tr);
            l.s("x.type at ", Tr);     l.h(ORD(x.type), Tr);
            l.s("H, y.type at ", Tr);  l.h(ORD(y.type), Tr);  l.sn("H.", Tr);
            *)
            ORS.Mark("illegal assignment")
          END
        ELSIF sym = ORS.eql THEN ORS.Mark("should be :=");  ORS.Get(sym);  expression(y)
        ELSIF sym = ORS.lparen THEN (*procedure call*)
          ORS.Get(sym);
          IF (x.type.form = ORB.Proc) & (x.type.base.form = ORB.NoTyp) THEN
            ORG.PrepCall(x, saved);  ParamList(x);  ORG.Call(x, saved)
          ELSE ORS.Mark("not a procedure");  ParamList(x)
          END
        ELSIF x.type.form = ORB.Proc THEN (*procedure call without parameters*)
          IF x.type.nofpar > 0 THEN ORS.Mark("missing parameters") END;
          IF x.type.base.form = ORB.NoTyp THEN
            ORG.PrepCall(x, saved);  ORG.Call(x, saved)
          ELSE
            ORS.Mark("not a procedure")
          END
        ELSIF x.extclass = ORB.Typ THEN ORS.Mark("illegal assignment")
        ELSE ORS.Mark("not a procedure")
        END
      END
    ELSIF sym = ORS.if THEN
      ORS.Get(sym); expression(x); CheckBool(x); ORG.CFJump(x);
      Check(ORS.then, "no THEN");
      StatSequence(ann); L0 := 0;
      WHILE sym = ORS.elsif DO
        ORS.Get(sym);
        ORG.FJump(L0);
        ORG.FixLink(x.offset);
        expression(x);  CheckBool(x);
        ORG.CFJump(x);
        Check(ORS.then, "no THEN");
        StatSequence(ann)
      END;
      IF sym = ORS.else THEN
        ORS.Get(sym);  ORG.FJump(L0);  ORG.FixLink(x.offset);
        StatSequence(ann)
      ELSE
        ORG.FixLink(x.offset)
      END;
      ORG.FixLink(L0); Check(ORS.end, "no END")
    ELSIF sym = ORS.while THEN
      ORS.Get(sym); L0 := ORG.Here(); expression(x); CheckBool(x); ORG.CFJump(x);
      Check(ORS.do, "no DO");  StatSequence(ann);
      ORG.BJump(L0);
      WHILE sym = ORS.elsif DO
        ORS.Get(sym);  ORG.FixLink(x.offset);  expression(x);  CheckBool(x);  ORG.CFJump(x);
        Check(ORS.do, "no DO");  StatSequence(ann);  ORG.BJump(L0)
      END;
      ORG.FixLink(x.offset);
      Check(ORS.end, "no END")
    ELSIF sym = ORS.repeat THEN
      ORS.Get(sym);  L0 := ORG.Here();  StatSequence(ann);
      IF sym = ORS.until THEN
        ORS.Get(sym);  expression(x);  CheckBool(x);  ORG.CBJump(x, L0)
      ELSE ORS.Mark("missing UNTIL")
      END
    ELSIF sym = ORS.for THEN  (* FOR val(x) := ini(y) TO lim(z) BY step(w) *)
      ORS.Get(sym);
      IF sym # ORS.ident THEN ORS.Mark("identifier expected")
      ELSE
        qualident(obj);  ORG.MakeItem(x, obj, level);  CheckInt(x);  CheckReadOnly(x);
        IF sym # ORS.becomes THEN ORS.Mark(":= expected")
        ELSE
          ORS.Get(sym);  expression(y);  CheckInt(y); ORG.For0(x, y); L0 := ORG.Here();
          Check(ORS.to, "TO expected");
          expression(z);  CheckInt(z);  obj.rdo := TRUE;
          IF sym = ORS.by THEN ORS.Get(sym); expression(w); CheckConst(w); CheckInt(w)
          ELSE ORG.MakeConstItem(w, ORB.intType, 1)
          END;
          Check(ORS.do, "DO expected");  ORG.For1(x, y, z, w, L1);  (* val, ini, lim, step *)
          StatSequence(ann); Check(ORS.end, "END expected");
          ORG.For2(x, y, w); ORG.BJump(L0); ORG.FixLink(L1); obj.rdo := FALSE
        END
      END
    ELSIF sym = ORS.case THEN
      ORS.Get(sym);
      IF sym = ORS.ident THEN
        qualident(obj);  orgtype := obj.type;
        IF (orgtype.form = ORB.Pointer) OR (orgtype.form = ORB.Record) & (obj.class = ORB.Par) THEN
          Check(ORS.of, "OF expected");  TypeCase(obj, x, ann);  L0 := 0;
          WHILE sym = ORS.bar DO
            ORS.Get(sym);  ORG.FJump(L0);  ORG.FixLink(x.offset);
            obj.type := orgtype;  TypeCase(obj, x, ann)
          END;
          ORG.FixLink(x.offset);  ORG.FixLink(L0);  obj.type := orgtype
        ELSE ORS.Mark("numeric case not implemented");
          Check(ORS.of, "OF expected");  SkipCase(ann);
          WHILE sym = ORS.bar DO SkipCase(ann) END
        END
      ELSE ORS.Mark("ident expected")
      END;
      Check(ORS.end, "no END")
    END;
    ORG.CheckRegs("StatSequence");
    IF sym = ORS.semicolon THEN ORS.Get(sym)
    ELSIF sym < ORS.semicolon THEN ORS.Mark("missing semicolon?")
    END
  UNTIL sym > ORS.semicolon;
  ORG.AddLineAnnotation(ann)
END StatSequence;

(* Types and declarations *)

PROCEDURE IdentList(class: INTEGER;  VAR first: ORB.Object);
VAR obj: ORB.Object;
BEGIN
  IF sym = ORS.ident THEN
    ORB.NewObj(first, ORS.id, class);  ORS.Get(sym);  CheckExport(first.expo);
    WHILE sym = ORS.comma DO
      ORS.Get(sym);
      IF sym = ORS.ident THEN ORB.NewObj(obj, ORS.id, class);  ORS.Get(sym);  CheckExport(obj.expo)
      ELSE ORS.Mark("ident?")
      END
    END;
    IF sym = ORS.colon THEN ORS.Get(sym) ELSE ORS.Mark(":?") END
  ELSE first := NIL
  END
END IdentList;

PROCEDURE ArrayType(VAR type: ORB.Type);
VAR x: X64.Item;  typ: ORB.Type;  len: INTEGER;
BEGIN NEW(typ); typ.form := ORB.NoTyp;
  expression(x);
  IF (x.extclass = ORB.Const) & (x.type.form = ORB.Int64) & (x.n >= 0) THEN len := x.n
  ELSE len := 1;  ORS.Mark("not a valid length")
  END;
  IF sym = ORS.of THEN ORS.Get(sym); Type(typ.base);
    IF (typ.base.form = ORB.Array) & (typ.base.len < 0) THEN ORS.Mark("dyn array not allowed") END
  ELSIF sym = ORS.comma THEN ORS.Get(sym); ArrayType(typ.base)
  ELSE ORS.Mark("missing OF"); typ.base := ORB.intType
  END;
  typ.size := len * typ.base.size;  (* Was: (len * typ.base.size + 7) DIV 8 * 8 *)
  typ.form := ORB.Array; typ.len := len; type := typ
END ArrayType;

PROCEDURE Alignment(type: ORB.Type): INTEGER;
VAR result, align: INTEGER;  field: ORB.Object;
BEGIN
  IF type.form = ORB.Array THEN
    result := Alignment(type.base)
  ELSIF type.form = ORB.Record THEN
    result := 0;  field := type.dsc;
    WHILE field # NIL DO
      align := Alignment(field.type);
      IF align > result THEN result := align END;
      field := field.next
    END
  ELSE
    result := type.size
  END
RETURN result END Alignment;

PROCEDURE Align(VAR adr: INTEGER; size: INTEGER);
(* Advance adr to be aligned suitably for a variable of given size *)
BEGIN
  IF    size > 4 THEN adr := (adr + 7) DIV 8 * 8
  ELSIF size > 2 THEN adr := (adr + 3) DIV 4 * 4
  ELSIF size > 1 THEN adr := (adr + 1) DIV 2 * 2
  END
END Align;

PROCEDURE RecordType(VAR type: ORB.Type; hosted: BYTE);
VAR obj, obj0, new, bot, base: ORB.Object;
    typ, tp: ORB.Type;
    offset, off, align, n: INTEGER;
BEGIN NEW(typ);
  typ.form   := ORB.NoTyp;
  typ.base   := NIL;
  typ.mno    := -level;
  typ.nofpar := 0;
  typ.hosted := hosted;
  offset     := 0;
  bot        := NIL;
  IF sym = ORS.lparen THEN
    ORS.Get(sym);  (*record extension*)
    IF level # 0 THEN ORS.Mark("extension of local types not implemented") END;
    IF sym = ORS.ident THEN
      qualident(base);
      IF base.class = ORB.Typ THEN
        IF base.type.form = ORB.Record THEN typ.base := base.type
        ELSE typ.base := ORB.intType;  ORS.Mark("invalid extension")
        END;
        typ.nofpar := typ.base.nofpar + 1;  (*"nofpar" here abused for extension level*)
        bot := typ.base.dsc; offset := typ.base.size
      ELSE ORS.Mark("type expected")
      END
    ELSE ORS.Mark("ident expected")
    END;
    Check(ORS.rparen, "no )")
  END;
  WHILE sym = ORS.ident DO  (*fields*)
    n := 0;  obj := bot;
    WHILE sym = ORS.ident DO
      obj0 := obj;
      WHILE (obj0 # NIL) & (obj0.name # ORS.id) DO obj0 := obj0.next END;
      IF obj0 # NIL THEN ORS.Mark("mult def") END;
      NEW(new);  new.name := ORS.id;  new.class := ORB.Fld;  new.next := obj;  obj := new;  INC(n);
      ORS.Get(sym);  CheckExport(new.expo);
      IF (sym # ORS.comma) & (sym # ORS.colon) THEN ORS.Mark("comma expected")
      ELSIF sym = ORS.comma THEN ORS.Get(sym)
      END
    END;
    Check(ORS.colon, "colon expected");
    Type(tp);
    IF (tp.form = ORB.Array) & (tp.len < 0) THEN ORS.Mark("dyn array not allowed") END;
    Align(offset, Alignment(tp));
    offset := offset + n * tp.size;  off := offset;  obj0 := obj;
    WHILE obj0 # bot DO
      obj0.type := tp;  obj0.lev := 0;  off := off - tp.size;
      obj0.val := off;  obj0 := obj0.next
    END;
    bot := obj;
    IF sym = ORS.semicolon THEN ORS.Get(sym) ELSIF sym # ORS.end THEN ORS.Mark(" ;  or END") END
  END;
  typ.form := ORB.Record;  typ.dsc := bot;  typ.size := offset;
  type := typ
END RecordType;

(* Formal parameter section - one or more comma separated vars of one type   *)
(* Each parameter takes either one or two 64 bit cells on the stack          *)
(* Parameter addresses advance downwards corresponding to x86 push behaviour *)
PROCEDURE FPSection(VAR adr: INTEGER;  VAR nofpar: INTEGER);
VAR obj, first: ORB.Object;  tp: ORB.Type;
    parsize: INTEGER;  cl: INTEGER;  rdo: BOOLEAN;
BEGIN
  IF sym = ORS.var THEN ORS.Get(sym);  cl := ORB.Par ELSE cl := ORB.Var END;
  IdentList(cl, first);  FormalType(tp, 0);  rdo := FALSE;

  IF (cl = ORB.Var) & (tp.form >= ORB.Array) THEN
    cl := ORB.Par;  rdo := TRUE
  END;
  IF (tp.form = ORB.Array) & (tp.len < 0)
  OR (tp.form = ORB.Record) THEN  (* open arrays and records need a second *)
    parsize := 2 * ORG.WordSize   (* word for length or type tag           *)
  ELSE parsize := ORG.WordSize
  END;
  obj := first;
  WHILE obj # NIL DO
    INC(nofpar);  obj.class := cl;  obj.type := tp;  obj.rdo := rdo;  obj.lev := level;
    DEC(adr, parsize);
    obj.val := adr;
    obj := obj.next
  END
END FPSection;

PROCEDURE ProcedureType(ptype: ORB.Type);
VAR obj: ORB.Object;  offset: INTEGER;  nofpar: INTEGER;
BEGIN ptype.base := ORB.noType;  offset := 0;  nofpar := 0;  ptype.dsc := NIL;
  IF sym = ORS.lparen THEN                     (* Parse formal parameters *)
    ORS.Get(sym);
    IF sym = ORS.rparen THEN ORS.Get(sym)
    ELSE
      FPSection(offset, nofpar);
      WHILE sym = ORS.semicolon DO ORS.Get(sym); FPSection(offset, nofpar) END;
      Check(ORS.rparen, "no )")
    END;
    IF sym = ORS.colon THEN                    (* Parse function result type *)
      ORS.Get(sym);
      IF sym = ORS.ident THEN
        qualident(obj);  ptype.base := obj.type;
        IF ~((obj.class = ORB.Typ) & (obj.type.form IN {ORB.Byte .. ORB.Pointer, ORB.Proc})) THEN
          ORS.Mark("illegal function type")
        END
      ELSE ORS.Mark("type identifier expected")
      END
    END
  END;
  ptype.nofpar := nofpar;
  ptype.len    := -offset;
END ProcedureType;

PROCEDURE FormalType0(VAR typ: ORB.Type;  dim: INTEGER);
VAR obj: ORB.Object;  dmy: INTEGER;
BEGIN
  IF sym = ORS.ident THEN
    qualident(obj);
    IF obj.class = ORB.Typ THEN typ := obj.type ELSE ORS.Mark("not a type");  typ := ORB.intType END
  ELSIF sym = ORS.array THEN
    ORS.Get(sym);  Check(ORS.of, "OF ?");
    IF dim >= 1 THEN ORS.Mark("multi-dimensional open arrays not implemented") END;
    NEW(typ);  typ.form := ORB.Array;  typ.len := -1;  typ.size := 2*ORG.WordSize;
    FormalType(typ.base, dim+1)
  ELSIF sym = ORS.procedure THEN
    ORS.Get(sym);  ORB.OpenScope;
    NEW(typ);  typ.form := ORB.Proc;  typ.size := ORG.WordSize;
    typ.hosted := ORB.Nohost;  dmy := 0;
    ProcedureType(typ);
    typ.dsc := ORB.topScope.next;  ORB.CloseScope
  ELSE ORS.Mark("identifier expected");  typ := ORB.noType
  END
END FormalType0;

PROCEDURE CheckRecLevel(lev: INTEGER);
BEGIN
  IF lev # 0 THEN ORS.Mark("ptr base must be global") END
END CheckRecLevel;

PROCEDURE Type0(VAR type: ORB.Type);
VAR obj: ORB.Object;  ptbase: PtrBase;  hosted: BYTE;
BEGIN type := ORB.intType;  (*sync*)
  IF (sym # ORS.ident) & (sym < ORS.array) THEN ORS.Mark("not a type");
    REPEAT ORS.Get(sym) UNTIL (sym = ORS.ident) OR (sym >= ORS.array)
  END;
  IF sym = ORS.ident THEN
    qualident(obj);
    IF obj.class = ORB.Typ THEN
      IF (obj.type # NIL) & (obj.type.form # ORB.NoTyp) THEN type := obj.type END
    ELSE ORS.Mark("not a type or undefined")
    END
  ELSIF sym = ORS.array THEN ORS.Get(sym);  ArrayType(type)
  ELSIF sym = ORS.record THEN
    ORS.Get(sym);  CheckHosted(hosted, {ORB.Nogc});  RecordType(type, hosted);  Check(ORS.end, "no END")
  ELSIF sym = ORS.pointer THEN
    ORS.Get(sym);  CheckHosted(hosted, {ORB.Nogc});  Check(ORS.to, "no TO");
    NEW(type); type.form   := ORB.Pointer; type.size   := ORG.WordSize; type.base   := ORB.intType;
    type.hosted := hosted;
    IF sym = ORS.ident THEN
      obj := ORB.thisObj();
      IF obj # NIL THEN
        IF (obj.class = ORB.Typ) & (obj.type.form IN {ORB.Record, ORB.NoTyp}) THEN
          CheckRecLevel(obj.lev); type.base := obj.type;
          IF (type.hosted # ORB.Nogc) & (obj.type.hosted = ORB.Nogc) THEN
            ORS.Mark("Garbage collected pointer may not point to uncollected record")
          END;
        ELSIF obj.class = ORB.Mod THEN ORS.Mark("external base type not implemented")
        ELSE ORS.Mark("no valid base type")
        END
      ELSE CheckRecLevel(level);  (*enter into list of forward references to be fixed in Declarations*)
        NEW(ptbase); ptbase.name := ORS.id; ptbase.type := type; ptbase.next := pbsList; pbsList := ptbase
      END;
      ORS.Get(sym)
    ELSE Type(type.base);
      IF (type.base.form # ORB.Record) OR (type.base.typobj = NIL) THEN ORS.Mark("must point to named record") END;
      IF (type.hosted # ORB.Nogc) & (type.base.hosted = ORB.Nogc) THEN
        ORS.Mark("Garbage collected pointer may not point to uncollected record")
      END;
      CheckRecLevel(level)
    END
  ELSIF sym = ORS.procedure THEN
    ORS.Get(sym);  ORB.OpenScope;
    NEW(type);  type.form := ORB.Proc;  type.size := ORG.WordSize;
    CheckHosted(type.hosted, {ORB.WinABI, ORB.LinABI});
    ProcedureType(type);  type.dsc := ORB.topScope.next;  ORB.CloseScope
  ELSE ORS.Mark("illegal type")
  END
END Type0;


PROCEDURE Declarations(VAR varsize: INTEGER);
VAR obj, first: ORB.Object;
  x: X64.Item; tp: ORB.Type; ptbase: PtrBase;
  expo: BOOLEAN; id: ORS.Ident;
BEGIN (*sync*) pbsList := NIL;
  IF (sym < ORS.const) & (sym # ORS.end) & (sym # ORS.return) THEN ORS.Mark("declaration?");
    REPEAT ORS.Get(sym) UNTIL (sym >= ORS.const) OR (sym = ORS.end) OR (sym = ORS.return)
  END;
  IF sym = ORS.const THEN
    ORS.Get(sym);
    WHILE sym = ORS.ident DO
      id := ORS.id;  ORS.Get(sym);  CheckExport(expo);
      IF sym = ORS.eql THEN ORS.Get(sym) ELSE ORS.Mark("= ?") END;
      expression(x);
      IF (x.type.form = ORB.String) & (x.n = 2) THEN ASSERT(X64.Mode(x) = X64.String); ORG.StrToChar(x) END;
      ORB.NewObj(obj, id, ORB.Const);  obj.expo := expo;
      IF (x.extclass = ORB.Const) OR (x.type.form = ORB.String) THEN
        obj.type := x.type;
        IF x.type.form = ORB.String THEN
          obj.val := x.offset;    obj.lev := x.n
        ELSE
          obj.val := x.n;  obj.lev := 0
        END
      ELSE ORS.Mark("expression not constant");  obj.type := ORB.intType
      END;
      Check(ORS.semicolon, "; missing")
    END
  END;
  IF sym = ORS.type THEN
    ORS.Get(sym);
    WHILE sym = ORS.ident DO
      id := ORS.id;  ORS.Get(sym);  CheckExport(expo);
      IF sym = ORS.eql THEN ORS.Get(sym) ELSE ORS.Mark("=?") END;
      Type(tp);
      ORB.NewObj(obj, id, ORB.Typ); obj.type := tp; obj.expo := expo; obj.lev := level;
      IF tp.typobj = NIL THEN tp.typobj := obj END;
      IF expo & (obj.type.form = ORB.Record) THEN obj.exno := 1 END;
      IF tp.form = ORB.Record THEN
        ptbase := pbsList;  (*check whether this is base of a pointer type;  search and fixup*)
        WHILE ptbase # NIL DO
          IF obj.name = ptbase.name THEN
            ptbase.type.base := obj.type;
            IF (ptbase.type.base.hosted = ORB.Nogc) & (ptbase.type.hosted # ORB.Nogc) THEN
              ORS.Mark("Garbage collected pointer may not point to uncollected record")
            END
          END;
          ptbase := ptbase.next
        END;
        IF level = 0 THEN ORG.BuildTD(tp, dc) END (* type descriptor;  len used as its address *)
      END;
      Check(ORS.semicolon, "; missing")
    END
  END;
  IF sym = ORS.var THEN
    ORS.Get(sym);
    WHILE sym = ORS.ident DO
      IdentList(ORB.Var, first); Type(tp);
      obj := first;
      WHILE obj # NIL DO
        obj.type := tp;  obj.lev  := level;
        Align(varsize, tp.size);
        obj.val := varsize;  varsize := varsize + obj.type.size;
        IF obj.expo THEN obj.exno := 1 END;
        obj := obj.next
      END;
      Check(ORS.semicolon, "; missing")
    END
  END;
  varsize := (varsize + 7) DIV 8 * 8;
  ptbase  := pbsList;
  WHILE ptbase # NIL DO
    IF ptbase.type.base.form = ORB.Int64 THEN ORS.Mark("undefined pointer base of") END;
    ptbase := ptbase.next
  END;
  IF (sym >= ORS.const) & (sym <= ORS.var) THEN ORS.Mark("declaration in bad order") END
END Declarations;


PROCEDURE ProcedureDecl;
VAR proc:        ORB.Object;
    obj:         ORB.Object;
    type:        ORB.Type;
    procid:      ORS.Ident;
    x:           X64.Item;
    parmsize:    INTEGER;
    locsize:     INTEGER;
    framesize:   INTEGER;
    L:           INTEGER;
    i:           INTEGER;
    longestname: INTEGER;
    hosted:      BYTE;
    ann:         ORG.BodyAnnotation;
BEGIN ORS.Get(sym);
  CheckHosted(hosted, {ORB.LinABI, ORB.Syscall, ORB.WinABI});

  IF hosted = ORB.Syscall THEN
    IF sym = ORS.int THEN
      L := ORS.ival;  ORS.Get(sym)
    ELSE
      L := 0;  ORS.Mark("Missing syscall number");
    END;
  END;

  IF sym = ORS.ident THEN
    procid := ORS.id;  ORS.Get(sym);
    ORB.NewObj(proc, ORS.id, ORB.Const);
    NEW(type);  type.form := ORB.Proc;  type.size := ORG.WordSize;
    type.hosted := hosted;
    proc.type := type;  proc.val := -1;  proc.lev := level;
    CheckExport(proc.expo);
    IF proc.expo THEN
      IF hosted # ORB.Syscall THEN
        proc.exno := 1
      ELSE
        ORS.Mark("Cannot export Linux syscall procedure.");
        proc.expo := FALSE
      END
    END;
    ORB.OpenScope;  INC(level);  type.base := ORB.noType;
    ProcedureType(type);  (*formal parameter list*)

    IF hosted = ORB.Syscall THEN  (* no body *)

      type.dsc := ORB.topScope.next;
      proc.val := L

    ELSE
      ORG.NewBodyAnnotation(procid, ann);
      Check(ORS.semicolon, "no ;");
      parmsize := type.len;
      locsize := 0;
      Declarations(locsize);

      IF hosted = ORB.Nohost THEN  (* Oberon ABI *)
        framesize := parmsize + locsize + 8;  (* Frame includes return address *)
      ELSIF hosted = ORB.LinABI THEN  (* Linux ABI *)
        framesize := parmsize + locsize + 8 + 48;  (* Frame includes return address *)
      ELSE ASSERT(hosted = ORB.WinABI);  (* Windows ABI *)
        framesize := parmsize + locsize + 8 + 64;  (* Frame includes return address *)
      END;
      proc.val := ORG.Here();
      type.dsc := ORB.topScope.next;

      (* FPSection has recorded parameter offsets in obj.val. All parameter  *)
      (* offsets are negative corresponding to val being the offset of the   *)
      (* previous parameter minus 8 or 16 depending on the parameter size.   *)
      (* For normal parameter passing these are the correct offsets relative *)
      (* to the initial stack position before pushing parameters, so we need *)
      (* to add the framesize to each parameter offset to make them relative *)
      (* to the value of rsp during procedure excution.                      *)
      (* For hosted procedures the job is a little more complex, as Windows  *)
      (* pushes parameters in reverse order. Fortunately hosted parameter    *)
      (* passing is limited to 8 byte parameters: we do not support passing  *)
      (* of arrays or records other than by the use of SYSTEM.ADR.           *)

      IF ORS.ListCodegen THEN
        l.CatchupSource;
        l.s("Procedure declaration '", Tr);  l.s(procid, Tr);  l.sn("'.", Tr);
        (* --- dump objects --- *)
        l.s("nofpar ", Tr);        l.i(type.nofpar, Tr);
        l.s(", parmsize: ",  Tr);  l.h(parmsize, Tr);
        l.s("H, locsize: ",   Tr); l.h(locsize, Tr);
        l.s("H, framesize: ", Tr); l.h(framesize, Tr); l.sn("H.", Tr);
        longestname := 0;  obj := type.dsc;
        WHILE obj # NIL DO
          IF H.Length(obj.name) > longestname THEN longestname := H.Length(obj.name) END;
          obj := obj.next
        END
      END;

      (* Fixup parameter offsets now that we know the stack frame size *)
      obj := type.dsc;  i := 0;
      WHILE (obj # NIL) & (i < type.nofpar) DO
        ASSERT(obj.class IN {ORB.Var, ORB.Par});  ASSERT(obj.val < 0);
        IF hosted = ORB.Nohost THEN  (* Oberon ABI *)

          INC(obj.val, framesize)  (* address relative to run time rsp *)

        ELSIF hosted = ORB.LinABI THEN  (* Linux ABI *)

          IF obj.val >= -48 THEN
            obj.val := locsize - 8 - obj.val   (* Params 1 to 6 follow local variables *)
          ELSE
            obj.val := locsize + 48 - obj.val  (* Params 7+ are above return address *)
          END;

        ELSE ASSERT(hosted = ORB.WinABI); (* Windows ABI *)

          obj.val := framesize - type.len - obj.val - 8;  (* Note - all hosted parms are 8 bytes *)

        END;
        INC(i); obj := obj.next
      END;

      (* List parameters and local variable *)
      IF ORS.ListCodegen THEN
        obj := type.dsc;  i := 0;
        WHILE obj # NIL DO
          IF i < type.nofpar THEN
            l.s("Param ", Tr); l.i(i, Tr);
          ELSE
            l.s("Local ", Tr); l.i(i - type.nofpar, Tr)
          END;
          l.s(" ", Tr);        l.Class(obj.class, Tr);
          l.s(" ", Tr);        l.sl(obj.name, longestname, Tr);
          l.s(" adr ", Tr);    l.hz(obj.val, 6, Tr);
          l.s("H type ", Tr);  l.Type(obj.type, Tr);   l.sn(".", Tr);
          INC(i); obj := obj.next
        END
      END;

      (* Parse nested procedures *)
      IF sym = ORS.procedure THEN
        L := 0;  ORG.FJump(L);
        REPEAT ProcedureDecl;  Check(ORS.semicolon, "no ;") UNTIL sym # ORS.procedure;
        ORG.FixLink(L);  proc.val := ORG.Here();  proc.type.dsc := ORB.topScope.next
      END;

      (* Compile procedure body *)
      ORG.Enter(parmsize, locsize, hosted);
      IF sym = ORS.begin THEN ORS.Get(sym);  StatSequence(ann) END;
      IF sym = ORS.return THEN
        ORG.AddLineAnnotation(ann);
        ORS.Get(sym);  expression(x);
        IF type.base = ORB.noType THEN ORS.Mark("this is not a function")
        ELSIF ~CompTypes(type.base, x.type, FALSE) THEN ORS.Mark("wrong result type")
        END;
        ORG.AddLineAnnotation(ann)
      ELSIF type.base.form # ORB.NoTyp THEN
        ORS.Mark("function without result");  type.base := ORB.noType
      END;
      Check(ORS.end, "no END");
      IF sym = ORS.ident THEN
        IF ORS.id # procid THEN ORS.Mark("no match") END;
        ORS.Get(sym)
      ELSE ORS.Mark("no proc id")
      END;
      ORG.Return(type.base.form, x, parmsize, locsize, hosted);
      ORG.AddLineAnnotation(ann)
    END;
    ORB.CloseScope;  DEC(level)
  END
END ProcedureDecl;


PROCEDURE Import;
VAR impid, impid1: ORS.Ident;
BEGIN
  IF sym = ORS.ident THEN
    impid := ORS.id; ORS.Get(sym);
    IF sym = ORS.becomes THEN
      ORS.Get(sym);
      IF sym = ORS.ident THEN impid1 := ORS.id;  ORS.Get(sym)
      ELSE ORS.Mark("id expected"); impid1 := impid
      END
    ELSE impid1 := impid
    END;
    ORB.Import(impid, impid1)
  ELSE ORS.Mark("id expected")
  END
END Import;


PROCEDURE Module*(VAR newsymbols: BOOLEAN);
VAR
  key:   INTEGER;
  exno:  INTEGER;
  obj:   ORB.Object;
  ann:   ORG.BodyAnnotation;
  start: INTEGER;
  ms:    INTEGER;
BEGIN
  start := H.Ticks();
  Texts.WriteString(W, "  compiling ");
  ORS.Get(sym);
  IF sym # ORS.module THEN
    ORS.Mark("must start with MODULE");
    (*H.wn; H.ws("Sym: "); H.wi(sym); H.ws(", '"); H.ws(ORS.id); H.wsn("'.");*)
  ELSE
    ORS.Get(sym);
    dc := 0;
    ORB.Init;  ORB.OpenScope;
    IF sym = ORS.ident THEN
      modid := ORS.id;  ORS.Get(sym);
      Texts.WriteString(W, modid);  Texts.Append(Texts.Log, W.buf)
    ELSE ORS.Mark("identifier expected")
    END;
    Check(ORS.semicolon, "no ;");  level := 0;  key := 0;

    IF sym = ORS.import THEN
      ORS.Get(sym);  Import;
      WHILE sym = ORS.comma DO ORS.Get(sym); Import END ;
      Check(ORS.semicolon, "; missing")
    END;
    ORG.Open(modid);
    Declarations(dc);
    ORG.SetDataSize((dc + 7) DIV 8 * 8);
    WHILE sym = ORS.procedure DO ProcedureDecl; Check(ORS.semicolon, "no ;") END;
    ORG.Header;
    IF sym = ORS.begin THEN ORS.Get(sym);
      ORG.NewBodyAnnotation(modid, ann);
      StatSequence(ann);
    END;
    Check(ORS.end, "no END");
    IF sym = ORS.ident THEN
      IF ORS.id # modid THEN ORS.Mark("no match") END;
      ORS.Get(sym)
    ELSE ORS.Mark("identifier missing")
    END;
    IF sym # ORS.period THEN ORS.Mark("period missing") END;
    (* Identify record descriptors that need exporting because *)
    (* they are referenced by exported pointer types.          *)
    obj := ORB.topScope.next;
    WHILE obj # NIL DO
      IF (obj.class = ORB.Typ)
       & (obj.type.form = ORB.Pointer)
       & (obj.type.base.typobj # NIL) THEN
        IF ORS.ListCodegen & (obj.type.base.typobj.exno = 0) THEN
          l.s("Adding type descriptor table export for ", Tr);
          l.s(obj.name, Tr);  l.s(" -> ", Tr);
          l.s(obj.type.base.typobj.name, Tr);  l.n(Tr);
        END;
        obj.type.base.typobj.exno := 1;
      END;
      obj := obj.next
    END;
    (* Allocate export numbers *)
    exno := 1;
    obj := ORB.topScope.next;
    WHILE obj # NIL DO
      IF obj.exno # 0 THEN obj.exno := exno; INC(exno) END;
      obj := obj.next
    END;
    IF ORS.errcnt = 0 THEN
      ORB.Export(modid, newsymbols, key);
      IF newsymbols THEN Texts.WriteString(W, " new symbol file") END;
      ORG.Close(modid, key, exno);
      Texts.WriteInt(W, X64.PC, 6);  Texts.WriteInt(W, dc, 6);  Texts.WriteHex(W, key);
      ms := (H.Ticks() - start) DIV 10;
      (*Texts.WriteInt(W, (H.Ticks() - start) DIV 10000, 4); *)
      Texts.WriteInt(W, ms DIV 1000, 4); Texts.Write(W, ".");
      Texts.WriteInt(W, ms MOD 1000 DIV 100, 1);
      Texts.WriteString(W, " ms")
    ELSE
      Texts.WriteLn(W);  Texts.WriteString(W, "compilation FAILED");
      H.SetExitCode(1)
    END;
    Texts.WriteLn(W);  Texts.Append(Texts.Log, W.buf);
    ORB.CloseScope;  pbsList := NIL
  END
END Module;

PROCEDURE Option(VAR S: Texts.Scanner);
BEGIN newSF := FALSE;
  IF S.nextCh = "/" THEN
    Texts.Scan(S); Texts.Scan(S);
    IF (S.class = Texts.Name) & (S.s[0] = "s") THEN newSF := TRUE END
  END
END Option;

PROCEDURE WriteTicks(t: INTEGER);
VAR ms: INTEGER;
BEGIN
    ms := t DIV 10;
    Texts.WriteInt(W, ms DIV 1000, 1);  Texts.Write(W, ".");
    Texts.WriteInt(W, ms MOD 1000 DIV 100, 1);
    Texts.WriteString(W, " ms");
END WriteTicks;

PROCEDURE Compile*;
VAR
  beg, end, time: INTEGER;
  T: Texts.Text;
  S: Texts.Scanner;
  start, ms: INTEGER;
  systemstart, processstart: INTEGER;
  systemend,   processend:   INTEGER;
BEGIN Texts.OpenScanner(S, Texts.Par.text, Texts.Par.pos); Texts.Scan(S);
  IF S.class = Texts.Char THEN
    IF S.c = "@" THEN
      Option(S); Texts.GetSelection(T, beg, end, time);
      IF time >= 0 THEN ORS.Init(T, beg); Module(newSF) END
    ELSIF S.c = "^" THEN
      Option(S); Texts.GetSelection(T, beg, end, time);
      IF time >= 0 THEN
        Texts.OpenScanner(S, T, beg); Texts.Scan(S);
        IF S.class = Texts.Name THEN
          Texts.WriteString(W, S.s); NEW(T); Texts.Open(T, S.s);
          IF T.len > 0 THEN ORS.Init(T, 0); Module(newSF) END
        END
      END
    END
  ELSE
    start := H.Ticks();  (*H.ProcessTimes(processstart, systemstart);*)
    WHILE S.class = Texts.Name DO
      NEW(T); Texts.Open(T, S.s);
      IF T.len > 0 THEN Option(S); ORS.Init(T, 0); Module(newSF)
      ELSE Texts.WriteString(W, S.s); Texts.WriteString(W, " not found");
        Texts.WriteLn(W); Texts.Append(Texts.Log, W.buf)
      END ;
      IF (T.len # 0) & (ORS.errcnt = 0) THEN Texts.Scan(S) ELSE S.class := 0 END
    END;
    (*
    Texts.WriteString(W, "  total ");
    ms := (H.Ticks() - start) DIV 10;
    Texts.WriteInt(W, ms DIV 1000, 1); Texts.Write(W, ".");
    Texts.WriteInt(W, ms MOD 1000 DIV 100, 1);
    Texts.WriteString(W, " ms");
    Texts.WriteLn(W); Texts.Append(Texts.Log, W.buf);
    *)
    (*H.ProcessTimes(processend, systemend);*)
    Texts.WriteString(W, "  elapsed ");  WriteTicks(H.Ticks() - start);
    (*
    Texts.WriteString(W, ", process ");  WriteTicks(processend - processstart);
    Texts.WriteString(W, ", system ");   WriteTicks(systemend  - systemstart);
    *)
    Texts.WriteLn(W); Texts.Append(Texts.Log, W.buf);
  END;
  Modules.Collect(0)  (* Trigger immediate garbage collection when ORP exits *)
END Compile;


BEGIN
  Texts.OpenWriter(W); Texts.WriteString(W, "OR Compiler  NW 8.3.2020 / DCWB 2024-05-10");
  Texts.WriteLn(W); Texts.Append(Texts.Log, W.buf);
  l.InitBuf(Tr);
  NEW(dummy);  dummy.class := ORB.Var;  dummy.type := ORB.intType;
  expression := expression0;  Type := Type0;  FormalType := FormalType0
END ORP.

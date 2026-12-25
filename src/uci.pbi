; ============================================================================
;  uci.pbi - UCI protocol front end
; ============================================================================
#NAME = "PBChess 1.1"
Global MainThread.i, OptHash.i = 64

Procedure StopSearch()
  If MainThread
    StopFlag = 1 : Pondering = 0 : Lim\infinite = 0
    WaitThread(MainThread) : MainThread = 0
  EndIf
EndProcedure

Procedure SyncThreads()                              ; give every helper the root position
  Protected i, *a.ThreadT = Th(0), *t.ThreadT
  For i = 0 To OptThreads - 1
    *t = Th(i)
    *t\tt = *TT : *t\ttn = TTN : *t\nodes = 0
    If i
      CopyPos(@*t\pos[0], @*a\pos[0]) : *t\base = *a\base
      CopyMemory(@*a\keys[0], @*t\keys[0], (*a\base + 1) * 8)
      *t\nrm = *a\nrm
      CopyMemory(@*a\rm[0], @*t\rm[0], IMax(*a\nrm, 1) * SizeOf(RootMove))
    EndIf
  Next
EndProcedure

Procedure NewGame()
  Protected i
  FillMemory(*TT, TTN * 64)
  For i = 0 To OptThreads - 1 : ClearThread(Th(i)) : Next
EndProcedure

Procedure.i CmdPosition(s.s)
  Protected *t.ThreadT = Th(0), i, mv.s, m, fen.s, n, q.PosT
  i = FindString(s, " moves")
  If i : mv = Trim(Mid(s, i + 6)) : s = Left(s, i - 1) : EndIf
  s = Trim(s)
  If Left(s, 3) = "fen" : fen = Trim(Mid(s, 4)) : Else : fen = #STARTFEN : EndIf
  If SetFen(@q, fen) = 0
    Out("info string invalid position, ignored")
    SetFen(@*t\pos[0], #STARTFEN) : *t\base = 0 : *t\keys[0] = *t\pos[0]\key
    ProcedureReturn 0
  EndIf
  CopyPos(@*t\pos[0], @q)
  *t\base = 0 : *t\keys[0] = *t\pos[0]\key
  n = CountString(mv, " ") + 1
  If mv <> ""
    For i = 1 To n
      s = StringField(mv, i, " ")
      If s = "" : Continue : EndIf
      m = ParseMove(@*t\pos[0], s)
      If m = 0 : Out("info string illegal move " + s) : Break : EndIf
      PlayRoot(*t, m)
    Next
  EndIf
  ProcedureReturn 1
EndProcedure

Procedure CmdGo(s.s)
  Protected i, n, w.s, v.q, *t.ThreadT = Th(0), us, tm.q, inc.q, mtg, filter.s, avail.q, q.LimitsT
  StopSearch()
  CopyMemory(@q, @Lim, SizeOf(LimitsT))
  Pondering = 0 : SoftT = 0 : HardT = 0 : StartT = NowMs()
  n = CountString(s, " ") + 1 : i = 1
  While i <= n
    w = StringField(s, i, " ") : v = Val(StringField(s, i + 1, " "))
    Select w
      Case "infinite" : Lim\infinite = 1
      Case "ponder" : Pondering = 1
      Case "wtime" : Lim\t[0] = v : Lim\timed = 1 : i + 1
      Case "btime" : Lim\t[1] = v : Lim\timed = 1 : i + 1
      Case "winc" : Lim\inc[0] = v : i + 1
      Case "binc" : Lim\inc[1] = v : i + 1
      Case "movestogo" : Lim\mtg = v : i + 1
      Case "depth" : Lim\depth = IMax(v, 1) : i + 1
      Case "nodes" : Lim\nodes = IMax(v, 1) : i + 1
      Case "mate" : Lim\mate = v : i + 1
      Case "movetime" : Lim\movetime = IMax(v, 1) : i + 1
      Case "searchmoves"
        filter = " "
        While i < n
          w = StringField(s, i + 1, " ")
          If Len(w) < 4 Or FindString("abcdefgh", Left(w, 1)) = 0 Or FindString("12345678", Mid(w, 2, 1)) = 0 : Break : EndIf
          filter + LCase(w) + " " : i + 1
        Wend
    EndSelect
    i + 1
  Wend
  us = *t\pos[0]\stm
  If Lim\movetime
    HardT = IMax(Lim\movetime - IMin(OptOverhead, Lim\movetime / 4), 1)
  ElseIf Lim\timed
    tm = Lim\t[us] : inc = Lim\inc[us] : mtg = Lim\mtg
    avail = IMax(tm - OptOverhead, 1)
    If mtg > 0
      mtg = IMin(mtg, 40)
      SoftT = (avail / mtg) + (inc * 3 / 4)
      If mtg = 1 : HardT = avail * 9 / 10 : Else : HardT = IMin(avail * 6 / 10, SoftT * 5) : EndIf
    Else
      SoftT = (avail / 24) + (inc * 3 / 4)
      HardT = IMin(avail * 45 / 100, SoftT * 5)
    EndIf
    HardT = IMax(HardT, 1)
    SoftT = IMax(IMin(SoftT, HardT * 8 / 10), 1)
  EndIf
  *t\nodeLimit = Lim\nodes
  RootMoves(*t, filter)
  If filter <> "" And *t\nrm = 0 : RootMoves(*t, "") : EndIf
  TTGen = (TTGen + 1) & 31
  SyncThreads()
  StopFlag = 0
  MainThread = CreateThread(@MainSearch(), *t)
EndProcedure

Procedure CmdSetOption(s.s)
  Protected i = FindString(LCase(s), " value "), name.s, v.s, n
  If i : v = Trim(Mid(s, i + 7)) : s = Left(s, i - 1) : EndIf
  name = LCase(Trim(ReplaceString(s, "name ", "", #PB_String_NoCase, 1, 1)))
  n = Val(v)
  Select name
    Case "hash"
      OptHash = Clamp(n, 1, 32768) : n = AllocTT(OptHash)
      If n <> OptHash : Out("info string only " + Str(n) + " MB hash available") : EndIf
    Case "threads" : SetThreads(Clamp(n, 1, 256))
    Case "multipv" : OptMultiPV = Clamp(n, 1, 218)
    Case "move overhead" : OptOverhead = Clamp(n, 0, 5000)
    Case "uci_chess960" : Chess960 = Bool(LCase(v) = "true")
    Case "uci_showwdl" : OptWDL = Bool(LCase(v) = "true")
    Case "clear hash" : FillMemory(*TT, TTN * 64)
    Case "ponder", "uci_analysemode", "uci_opponent"  ; accepted, nothing to change
    Default : Out("info string unknown option " + name)
  EndSelect
EndProcedure

Procedure Bench(depth.i)
  Protected i, f.s, n.q, t0.q = NowMs(), *t.ThreadT = Th(0)
  Restore BenchPos
  Read.s f
  NewGame()
  While f <> ""
    CmdPosition("fen " + f)
    CmdGo("depth " + Str(depth))
    WaitThread(MainThread) : MainThread = 0
    n + TotalNodes()
    Read.s f
  Wend
  t0 = IMax(NowMs() - t0, 1)
  Out("bench nodes " + Str(n) + " time " + Str(t0) + " nps " + Str(n * 1000 / t0))
EndProcedure

Procedure.i DoCommand(l.s)                           ; returns 0 on quit
  Protected c.s, r.s, *t.ThreadT = Th(0)
  l = Trim(ReplaceString(ReplaceString(l, #TAB$, " "), #CR$, ""))
  While FindString(l, "  ") : l = ReplaceString(l, "  ", " ") : Wend
  c = StringField(l, 1, " ") : r = Trim(Mid(l, Len(c) + 1))
  Select c
    Case "uci"
      Out("id name " + #NAME) : Out("id author ZebnClaude")
      Out("option name Hash type spin default 64 min 1 max 32768")
      Out("option name Threads type spin default 1 min 1 max 256")
      Out("option name Ponder type check default false")
      Out("option name MultiPV type spin default 1 min 1 max 218")
      Out("option name Move Overhead type spin default 20 min 0 max 5000")
      Out("option name Clear Hash type button")
      Out("option name UCI_Chess960 type check default false")
      Out("option name UCI_ShowWDL type check default false")
      Out("option name UCI_AnalyseMode type check default false")
      Out("uciok")
    Case "isready" : Out("readyok")
    Case "ucinewgame" : StopSearch() : NewGame()
    Case "position" : StopSearch() : CmdPosition(r)
    Case "go" : CmdGo(r)
    Case "stop" : StopSearch()
    Case "ponderhit" : StartT = NowMs() : Pondering = 0
    Case "setoption" : StopSearch() : CmdSetOption(r)
    Case "debug", "register", ""
    Case "quit" : StopSearch() : ProcedureReturn 0
    Case "d" : Out(GetFen(@*t\pos[0]))
    Case "eval" : StopSearch() : *t\ok[0] = 0 : *t\ok[1] = 0 : Out("eval " + Str(Evaluate(*t, 0)) + " (side to move), network " + Str(NetOK))
    Case "bench" : StopSearch() : If Val(r) : Bench(Val(r)) : Else : Bench(12) : EndIf
    Case "wait" : If MainThread : WaitThread(MainThread) : MainThread = 0 : EndIf    ; for scripts
    Default : Out("info string unknown command " + c)
  EndSelect
  ProcedureReturn 1
EndProcedure

Procedure UciLoop()
  Protected l.s, h = GetStdHandle_(#STD_INPUT_HANDLE), got.l, buf.a, line.s, *b = AllocateMemory(65536), n, cap = 65536
  ; reads stdin byte by byte through a buffer: works the same for a console and a pipe, and sees end of file
  Protected *in = AllocateMemory(65536), i
  Repeat
    If ReadFile_(h, *in, 65536, @got, 0) = 0 Or got = 0 : Break : EndIf
    For i = 0 To got - 1
      buf = PeekA(*in + i)
      If buf = 10
        l = PeekS(*b, n, #PB_Ascii) : n = 0
        If DoCommand(l) = 0 : ProcedureReturn : EndIf
      Else
        If n >= cap : cap * 2 : *b = ReAllocateMemory(*b, cap) : EndIf
        PokeA(*b + n, buf) : n + 1
      EndIf
    Next
  ForEver
  If n : DoCommand(PeekS(*b, n, #PB_Ascii)) : EndIf
  If MainThread And Lim\infinite = 0 And Pondering = 0 : WaitThread(MainThread) : MainThread = 0 : EndIf
  StopSearch()
EndProcedure

DataSection
  BenchPos:
  Data.s "r3k2r/p1ppqpb1/bn2pnp1/3PN3/1p2P3/2N2Q1p/PPPBBPPP/R3K2R w KQkq - 0 1"
  Data.s "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1"
  Data.s "r1bq1rk1/pp2ppbp/2np1np1/8/3NP3/2N1BP2/PPPQ2PP/R3KB1R w KQ - 3 9"
  Data.s "4rrk1/pp1n3p/3q2pQ/2p1pb2/2PP4/2P3N1/P2B2PP/4RRK1 b - - 7 19"
  Data.s "r1bbk1nr/pp3p1p/2n5/1N4p1/2Np1B2/8/PPP2PPP/2KR1B1R w kq - 0 13"
  Data.s "8/2p5/3p4/KP5r/1R3p1k/8/4P1P1/8 w - - 0 1"
  Data.s "5k2/7R/4P2p/5K2/p1r2P1p/8/8/8 b - - 0 1"
  Data.s "3q2k1/pb3p1p/4pbp1/2r5/PpN2N2/1P2P2P/5PP1/Q2R2K1 b - - 4 26"
  Data.s "2r3k1/1p2q1pp/2b1pr2/p1pp4/6Q1/1P1PP1R1/P1PN2PP/5RK1 w - - 0 17"
  Data.s "8/8/1p1kp1p1/p1pr1n1p/P6P/1R4P1/1P3PK1/1R6 b - - 15 45"
  Data.s ""
EndDataSection

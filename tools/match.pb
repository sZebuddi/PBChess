; ============================================================================
;  match.pb - plays two UCI engines against each other, prints Elo
;  match <engineA> <argsA|-> <engineB> <argsB|-> <game pairs> <concurrency> <go command | tc:base_ms+inc_ms> [options "Name=Value;..."|-] [seed] [max seconds]
; ============================================================================
EnableExplicit
XIncludeFile "../src/core.pbi"
Structure WorkerT
  id.i
  thread.i
EndStructure
Structure HistT
  p.PosT[2]
  keys.q[1024]
EndStructure
Global Pairs = Val(ProgramParameter(4)), Conc = Val(ProgramParameter(5)), Go.s = ProgramParameter(6), Opts.s = ProgramParameter(7), Seed.q = Val(ProgramParameter(8)), MaxSec = Val(ProgramParameter(9)), Dead
Global Dim Exe.s(1), Dim Arg.s(1), NextPair, Mx = CreateMutex(), W_, D_, L_, TL_, Bad_, Tc, Base.q, Inc.q, T0.q = ElapsedMilliseconds()
Global Dim Pent(4), QpcF.q, PlyTot.q
Exe(0) = ProgramParameter(0) : Arg(0) = ProgramParameter(1) : Exe(1) = ProgramParameter(2) : Arg(1) = ProgramParameter(3)
If Arg(0) = "-" : Arg(0) = "" : EndIf : If Arg(1) = "-" : Arg(1) = "" : EndIf
If Opts = "-" : Opts = "" : EndIf
If Left(Go, 3) = "tc:" : Tc = 1 : Base = Val(StringField(Mid(Go, 4), 1, "+")) : Inc = Val(StringField(Go, 2, "+")) : EndIf
QueryPerformanceFrequency_(@QpcF)
Procedure.d Ms()
  Protected c.q : QueryPerformanceCounter_(@c) : ProcedureReturn c * 1000.0 / QpcF
EndProcedure

Procedure.s WaitFor(prg, what.s, *score.Integer)
  Protected l.s, p
  While ProgramRunning(prg) Or AvailableProgramOutput(prg)
    l = ReadProgramString(prg)
    p = FindString(l, " score ")
    If p And *score
      If StringField(Mid(l, p + 7), 1, " ") = "cp" : *score\i = Val(StringField(Mid(l, p + 7), 2, " "))
      Else : *score\i = 30000 : If Val(StringField(Mid(l, p + 7), 2, " ")) <= 0 : *score\i = -30000 : EndIf : EndIf
    EndIf
    If Left(l, Len(what)) = what : ProcedureReturn l : EndIf
  Wend
  ProcedureReturn ""
EndProcedure

Procedure.i StartEngine(i)
  Protected p = RunProgram(Exe(i), Arg(i), "", #PB_Program_Open | #PB_Program_Read | #PB_Program_Write | #PB_Program_Hide), k
  If p = 0 : PrintN("cannot start " + Exe(i)) : End 1 : EndIf
  WriteProgramStringN(p, "uci") : WaitFor(p, "uciok", 0)
  For k = 1 To CountString(Opts, ";") + 1
    If Opts <> "" : WriteProgramStringN(p, "setoption name " + StringField(StringField(Opts, k, ";"), 1, "=") + " value " + StringField(StringField(Opts, k, ";"), 2, "=")) : EndIf
  Next
  ProcedureReturn p
EndProcedure

Procedure.i LegalCount(*p.PosT)
  Protected *l = AllocateMemory(2048), n = GenMoves(*p, *l, 0, #GEN_ALL)
  FreeMemory(*l) : ProcedureReturn n
EndProcedure

; result for white: 2 win, 1 draw, 0 loss
Procedure.i PlayGame(*h.HistT, wp, bp, opening.s, side0)
  Protected Dim pr(1), Dim clk.d(1), mv.s = opening, i, n, m, ply, sc, res = -1, dr, ww, l.s, t.d, c, k
  pr(0) = wp : pr(1) = bp : clk(0) = Base : clk(1) = Base
  SetFen(@*h\p[0], #STARTFEN) : *h\keys[0] = *h\p[0]\key
  For i = 1 To CountString(opening, " ") + 1
    m = ParseMove(@*h\p[0], StringField(opening, i, " ")) : MakeMove(@*h\p[0], @*h\p[1], m) : CopyPos(@*h\p[0], @*h\p[1])
    n + 1 : *h\keys[n] = *h\p[0]\key
  Next
  For i = 0 To 1 : WriteProgramStringN(pr(i), "ucinewgame") : WriteProgramStringN(pr(i), "isready") : WaitFor(pr(i), "readyok", 0) : Next
  Repeat
    c = *h\p[0]\stm
    If LegalCount(@*h\p[0]) = 0 : res = 1 : If *h\p[0]\checkers : res = c * 2 : EndIf : Break : EndIf
    k = 0 : For i = 4 To IMin(n, *h\p[0]\fifty) Step 2 : If *h\keys[n - i] = *h\p[0]\key : k + 1 : EndIf : Next
    If k >= 2 Or *h\p[0]\fifty >= 100 Or InsufficientMaterial(@*h\p[0]) Or n > 600 : res = 1 : Break : EndIf
    WriteProgramStringN(pr(c), "position startpos moves " + mv)
    t = Ms()
    If Tc
      WriteProgramStringN(pr(c), "go wtime " + Str(clk(0)) + " btime " + Str(clk(1)) + " winc " + Str(Inc) + " binc " + Str(Inc))
    Else
      WriteProgramStringN(pr(c), Go)
    EndIf
    l = WaitFor(pr(c), "bestmove", @sc)
    t = Ms() - t
    If Tc
      clk(c) - t
      If clk(c) < 0 : LockMutex(Mx) : TL_ + 1 : UnlockMutex(Mx) : res = c * 2 : Break : EndIf
      clk(c) + Inc
    EndIf
    m = ParseMove(@*h\p[0], StringField(l, 2, " "))
    If m = 0 And ProgramRunning(pr(c)) = 0 : LockMutex(Mx) : If Dead = 0 : PrintN("engine " + Str(c ! side0) + " stopped running (exit code " + Str(ProgramExitCode(pr(c))) + "), match aborted. Position: " + GetFen(@*h\p[0]) + " moves " + mv) : EndIf : Dead = 1 : UnlockMutex(Mx) : ProcedureReturn 0 : EndIf
    If m = 0 : LockMutex(Mx) : Bad_ + 1 : PrintN("BAD MOVE [" + l + "] by engine " + Str(c ! side0) + " running " + Str(ProgramRunning(pr(c))) + " exit " + Hex(ProgramExitCode(pr(c)), #PB_Long) + " in " + GetFen(@*h\p[0]) + " moves " + mv) : UnlockMutex(Mx) : res = c * 2 : Break : EndIf
    mv + " " + StringField(l, 2, " ")
    MakeMove(@*h\p[0], @*h\p[1], m) : CopyPos(@*h\p[0], @*h\p[1]) : n + 1 : *h\keys[n] = *h\p[0]\key
    If c : sc = -sc : EndIf
    If sc > 800 : ww = IMax(ww, 0) + 1 : ElseIf sc < -800 : ww = IMin(ww, 0) - 1 : Else : ww = 0 : EndIf
    If n > 80 And sc > -6 And sc < 6 : dr + 1 : Else : dr = 0 : EndIf
    If ww >= 8 : res = 2 : Break : ElseIf ww <= -8 : res = 0 : Break : ElseIf dr >= 14 : res = 1 : Break : EndIf
  ForEver
  LockMutex(Mx) : PlyTot + n : UnlockMutex(Mx)
  ProcedureReturn res
EndProcedure

Procedure.s Report()
  Protected n = W_ + D_ + L_, s.d, e.d, v.d, i, p.d, np, err.d
  If n = 0 : ProcedureReturn "" : EndIf
  s = (W_ + (D_ / 2.0)) / n
  For i = 0 To 4 : np + Pent(i) : Next
  For i = 0 To 4 : v + (Pent(i) * Pow((i / 4.0) - s, 2)) : Next
  If np : v = Sqr(v / np / np) : EndIf
  If s > 0.001 And s < 0.999
    e = -400 * Log10((1 / s) - 1)
    err = 1.96 * v * 400 / (Log(10) * s * (1 - s))
  Else : e = (s - 0.5) * 9998 : EndIf
  ProcedureReturn "games " + Str(n) + "  +" + Str(W_) + " =" + Str(D_) + " -" + Str(L_) + "  score " + StrD(s * 100, 1) + "%  Elo " + StrD(e, 1) + " +/- " + StrD(err, 1) + "  timeouts " + Str(TL_) + "  illegal " + Str(Bad_) + "  plies/game " + Str(PlyTot / n) + "  " + Str((ElapsedMilliseconds() - T0) / 1000) + "s"
EndProcedure

Procedure MatchThread(*w.WorkerT)
  Protected *h.HistT = AllocateMemory(SizeOf(HistT)), a = StartEngine(0), b = StartEngine(1), k, rnd.q, i, m, op.s, n, *l.MoveArr = AllocateMemory(4096), r1, r2, ok, mat
  Repeat
    LockMutex(Mx) : k = NextPair : NextPair + 1 : UnlockMutex(Mx)
    If k >= Pairs Or Dead Or (MaxSec And ElapsedMilliseconds() - T0 > MaxSec * 1000) : Break : EndIf
    rnd = (k + 1 + (Seed * 100003)) * 7046029254386353131 : For i = 0 To 9 : NextRnd(@rnd) : Next
    Repeat                                               ; random 8-ply opening without a big material swing
      SetFen(@*h\p[0], #STARTFEN) : op = "" : ok = 1
      For i = 1 To 8
        n = GenMoves(@*h\p[0], *l, 0, #GEN_ALL) : If n = 0 : ok = 0 : Break : EndIf
        m = *l\i[Shr(NextRnd(@rnd), 33) % n]\m
        If op <> "" : op + " " : EndIf : op + MoveStr(@*h\p[0], m)
        MakeMove(@*h\p[0], @*h\p[1], m) : CopyPos(@*h\p[0], @*h\p[1])
      Next
      If ok
        mat = Popc(*h\p[0]\c[0]) - Popc(*h\p[0]\c[1])
        If mat Or LegalCount(@*h\p[0]) = 0 Or *h\p[0]\checkers : ok = 0 : EndIf
        n = GenMoves(@*h\p[0], *l, 0, #GEN_NOISY) : If n > 1 : ok = 0 : EndIf
      EndIf
    Until ok
    r1 = PlayGame(*h, a, b, op, 0)
    r2 = 2 - PlayGame(*h, b, a, op, 1)
    If Dead : Break : EndIf
    LockMutex(Mx)
    For i = 0 To 1
      If i : r1 = r2 : Else : Pent(r1 + r2) + 1 : EndIf
      Select r1 : Case 2 : W_ + 1 : Case 1 : D_ + 1 : Default : L_ + 1 : EndSelect
    Next
    UnlockMutex(Mx)
  ForEver
  WriteProgramStringN(a, "quit") : WriteProgramStringN(b, "quit")
  WaitProgram(a, 2000) : WaitProgram(b, 2000)
EndProcedure

OpenConsole() : InitTables()
Define Dim ws.WorkerT(63), i
For i = 0 To Conc - 1 : ws(i)\id = i : ws(i)\thread = CreateThread(@MatchThread(), @ws(i)) : Next
For i = 0 To Conc - 1 : WaitThread(ws(i)\thread) : Next
PrintN(Report())
End

; endtest <engine> <nodes per move> <positions> <parallel> : wins random basic endings against itself?  Counts mates, 50-move and other draws
EnableExplicit
XIncludeFile "../src/core.pbi"
Global Eng.s = ProgramParameter(0), Ms = Val(ProgramParameter(1)), Num = Val(ProgramParameter(2)), Par = Val(ProgramParameter(3)), Mx = CreateMutex(), Nxt, Mates, Fifty, Other, Plies, Pcs.s, Why.s
Global Dim Fen.s(1000)
Procedure.s Best(prg)
  Protected l.s
  While ProgramRunning(prg)
    l = ReadProgramString(prg) : If Left(l, 9) = "bestmove " : ProcedureReturn StringField(l, 2, " ") : EndIf
  Wend
EndProcedure
Procedure Work(dummy)
  Protected prg = RunProgram(Eng, "", "", #PB_Program_Open | #PB_Program_Read | #PB_Program_Write | #PB_Program_Hide), g, mv.s, b.s, n, i, m, ply, r, k, c
  Protected *l.MoveArr = AllocateMemory(4096), p.PosT, q.PosT, Dim keys.q(1000)
  Repeat
    LockMutex(Mx) : g = Nxt : Nxt + 1 : UnlockMutex(Mx) : If g >= Num : Break : EndIf
    SetFen(@p, Fen(g)) : mv = "" : r = 0 : WriteProgramStringN(prg, "ucinewgame")
    For ply = 0 To 400
      keys(ply) = p\key : n = GenMoves(@p, *l, 0, #GEN_ALL)
      If n = 0 : r = 3 : If p\checkers : r = 1 : EndIf : Break : EndIf
      If p\fifty >= 100 : r = 2 : Break : EndIf
      If Popc(p\c[0] | p\c[1]) < 3 : r = 3 : Break : EndIf
      c = 0 : For k = 0 To ply - 1 : If keys(k) = p\key : c + 1 : EndIf : Next : If c >= 2 : r = 4 : Break : EndIf
      WriteProgramStringN(prg, "position fen " + Fen(g) + mv) : WriteProgramStringN(prg, "go nodes " + Str(Ms))
      b = Best(prg) : m = 0
      For i = 0 To n - 1 : If MoveStr(@p, *l\i[i]\m) = b : m = *l\i[i]\m : Break : EndIf : Next
      If m = 0 : r = 5 : Break : EndIf
      If mv = "" : mv = " moves" : EndIf : mv + " " + b : MakeMove(@p, @q, m) : CopyPos(@p, @q)
    Next
    LockMutex(Mx)
    If r = 1 : Mates + 1 : Plies + ply : ElseIf r = 2 : Fifty + 1 : Else : Other + 1 : Why + " " + Str(r) + ":" + GetFen(@p) : EndIf
    UnlockMutex(Mx)
  ForEver
  WriteProgramStringN(prg, "quit")
EndProcedure
OpenConsole() : InitTables()
Define e, g, i, s, rnd.q = 4242424242, p.PosT, Dim th(64), Dim b.s(63), f.s, x, y, em, *l = AllocateMemory(4096)
For e = 1 To 6
  Pcs = StringField("KQk KRk KBBk KBNk KPPk KRPkr", e, " ") : g = 0 : Nxt = 0 : Mates = 0 : Fifty = 0 : Other = 0 : Plies = 0 : Why = ""
  While g < Num
    For i = 0 To 63 : b(i) = "" : Next
    For i = 1 To Len(Pcs)
      Repeat : s = Shr(NextRnd(@rnd), 33) & 63
        If Mid(Pcs, i, 1) = "P" : s = 32 + (s & 15) : If Pcs = "KPPk" : s - 16 : EndIf : EndIf
      Until b(s) = ""
      b(s) = Mid(Pcs, i, 1)
    Next
    f = "" : For y = 7 To 0 Step -1 : em = 0 : For x = 0 To 7
      If b(y * 8 + x) = "" : em + 1 : Else : If em : f + Str(em) : em = 0 : EndIf : f + b(y * 8 + x) : EndIf
    Next : If em : f + Str(em) : EndIf : If y : f + "/" : EndIf : Next
    f + " w - - 0 1"
    If Pcs = "KBBk"                                  ; needs bishops on both colours
      x = 0 : For i = 0 To 63 : If b(i) = "B" : x + ((i + (i >> 3)) & 1) : EndIf : Next : If x <> 1 : Continue : EndIf
    EndIf
    If SetFen(@p, f) = 0 : Continue : EndIf
    If GenMoves(@p, *l, 0, #GEN_ALL) = 0 : Continue : EndIf
    Fen(g) = f : g + 1
  Wend
  For i = 1 To Par : th(i) = CreateThread(@Work(), 0) : Next : For i = 1 To Par : WaitThread(th(i)) : Next
  PrintN(LSet(Pcs, 7) + "mate " + Str(Mates) + "  50-move draw " + Str(Fifty) + "  other " + Str(Other) + "  average plies " + Str(Plies / IMax(Mates, 1)) + Left(Why, 300))
Next

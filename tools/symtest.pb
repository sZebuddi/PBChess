; symtest <net> : colour-flipped positions must get the same score from both evaluations
#NONET = 1
EnableExplicit
XIncludeFile "../src/core.pbi"
XIncludeFile "../src/eval.pbi"
XIncludeFile "../src/search.pbi"
Procedure Flip(*p.PosT, *q.PosT)
  Protected s, pc
  FillMemory(*q, SizeOf(PosT)) : FillMemory(@*q\b[0], 64, #EMPTY)
  For s = 0 To 63
    pc = *p\b[s] : If pc <> #EMPTY : pc = (pc + 6) % 12 : *q\b[s ! 56] = pc : TogglePiece(*q, pc, s ! 56) : EndIf
  Next
  *q\ksq[0] = *p\ksq[1] ! 56 : *q\ksq[1] = *p\ksq[0] ! 56 : *q\stm = *p\stm ! 1 : *q\ep = -1
  Finish(*q)
EndProcedure
OpenConsole() : InitTables() : InitHce()
Define f = ReadFile(#PB_Any, ProgramParameter(0)), g, ply, n, rnd.q = 987654321, a, b, h1, h2, bad, badh, cnt, *t.ThreadT, q.PosT
*Net = AllocateMemory(SizeOf(NetT)) : ReadData(f, *Net, SizeOf(NetT))
AllocTT(1) : SetThreads(1) : *t = Th(0) : *t\tt = *TT : *t\ttn = TTN
For g = 1 To 2000
  SetFen(@*t\pos[0], #STARTFEN)
  For ply = 0 To 119
    AccRefresh(*t, ply, 0) : AccRefresh(*t, ply, 1) : a = NnEval(*t, ply) : h1 = HceEval(@*t\pos[ply])
    Flip(@*t\pos[ply], @q)
    CopyPos(@*t\pos[130], @q) : AccRefresh(*t, 130, 0) : AccRefresh(*t, 130, 1) : b = NnEval(*t, 130) : h2 = HceEval(@q)
    cnt + 1 : If a <> b : bad + 1 : EndIf : If h1 <> h2 : badh + 1 : If badh < 3 : PrintN(GetFen(@*t\pos[ply]) + " " + Str(h1) + " " + Str(h2)) : EndIf : EndIf
    n = GenMoves(@*t\pos[ply], @*t\ss[ply + #SSO]\l[0], 0, #GEN_ALL) : If n = 0 : Break : EndIf
    DoMove(*t, @*t\ss[ply + #SSO], ply, *t\ss[ply + #SSO]\l[Shr(NextRnd(@rnd), 33) % n]\m)
  Next
Next
PrintN("positions " + Str(cnt) + ", network asymmetric " + Str(bad) + ", hand-written asymmetric " + Str(badh))
End bad + badh

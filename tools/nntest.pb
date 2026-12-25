; Random games: the incrementally updated network output must equal a full recompute. nntest <net>
#NONET = 1
EnableExplicit
XIncludeFile "../src/core.pbi"
XIncludeFile "../src/eval.pbi"
XIncludeFile "../src/search.pbi"
OpenConsole() : InitTables()
Define f = ReadFile(#PB_Any, ProgramParameter(0)), g, ply, n, m, rnd.q = 987654321, a, b, bad, cnt, q, *t.ThreadT
*Net = AllocateMemory(SizeOf(NetT)) : ReadData(f, *Net, SizeOf(NetT)) : NetOK = 1
AllocTT(1) : SetThreads(1) : *t = Th(0) : *t\tt = *TT : *t\ttn = TTN
For g = 1 To 4000
  Chess960 = g & 1
  If Chess960 : SetFen(@*t\pos[0], "bqnb1rkr/pp3ppp/3ppn2/2p5/5P2/P2P4/NPP1P1PP/BQ1BNRKR w HFhf - 2 9")
  ElseIf g % 4 = 0 : If SetFen(@*t\pos[0], "r3k2r/Pppp1ppp/1b3nbN/nP6/BBP1P3/q4N2/Pp1P2PP/R2Q1RK1 w kq - 0 1") = 0 : PrintN("bad fen") : End 2 : EndIf
  Else : SetFen(@*t\pos[0], #STARTFEN) : EndIf
  *t\ok[0] = 0 : *t\ok[1] = 0
  For ply = 0 To 119
    If Shr(NextRnd(@rnd), 40) & 3 = 0                 ; lazy: only evaluate now and then
      a = NnEval(*t, ply)
      For q = 0 To (ply * 2) + 1 : *t\ok[q] = 0 : Next
      AccRefresh(*t, ply, 0) : AccRefresh(*t, ply, 1)
      b = NnEval(*t, ply) : cnt + 1
      If a <> b : bad + 1 : EndIf
    EndIf
    n = GenMoves(@*t\pos[ply], @*t\ss[ply + #SSO]\l[0], 0, #GEN_ALL) : If n = 0 : Break : EndIf
    DoMove(*t, @*t\ss[ply + #SSO], ply, *t\ss[ply + #SSO]\l[Shr(NextRnd(@rnd), 33) % n]\m)
  Next
Next
PrintN("compared " + Str(cnt) + ", different " + Str(bad))
End bad

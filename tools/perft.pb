; Move generator test: compares node counts with the published perft values
EnableExplicit
XIncludeFile "../src/core.pbi"
OpenConsole()
InitTables()
Global *s.PerftStack = AllocateMemory(SizeOf(PerftStack)), bad, tot.q, t0.q = ElapsedMilliseconds()

; Every 16-bit move must be judged by IsLegal exactly as the generator does; keys must match a rebuild from FEN
Procedure Verify(ply, d)
  Protected *l.MoveArr = @*s\l[ply * 256], n, i, m, c, q.PosT, k
  n = GenMoves(@*s\p[ply], *l, 0, #GEN_NOISY) : n = GenMoves(@*s\p[ply], *l, n, #GEN_QUIET)
  For m = 0 To 65535
    If IsLegal(@*s\p[ply], m)
      c + 1 : k = 0
      For i = 0 To n - 1 : If *l\i[i]\m = m : k = 1 : EndIf : Next
      If k = 0 : bad + 1 : PrintN("IsLegal accepts " + MoveStr(@*s\p[ply], m) + " flag " + Str(m >> 12) + " in " + GetFen(@*s\p[ply])) : EndIf
    EndIf
  Next
  If c <> n : bad + 1 : PrintN("IsLegal count " + Str(c) + "/" + Str(n) + " " + GetFen(@*s\p[ply])) : EndIf
  If SetFen(@q, GetFen(@*s\p[ply])) = 0 Or q\key <> *s\p[ply]\key Or q\pawnKey <> *s\p[ply]\pawnKey Or q\npKey[0] <> *s\p[ply]\npKey[0] Or q\npKey[1] <> *s\p[ply]\npKey[1]
    bad + 1 : PrintN("key mismatch " + GetFen(@*s\p[ply]))
  EndIf
  If d
    For i = 0 To n - 1 Step 5
      MakeMove(@*s\p[ply], @*s\p[ply + 1], *l\i[i]\m)
      Verify(ply + 1, d - 1)
    Next
  EndIf
EndProcedure

Procedure T(fen.s, d, want.q)
  Protected r.q
  If SetFen(@*s\p[0], fen) = 0 : PrintN("bad fen " + fen) : bad + 1 : ProcedureReturn : EndIf
  r = Perft(*s, d, 0) : tot + r
  If r <> want : bad + 1 : Print("FAIL ") : Else : Print("ok   ") : EndIf
  PrintN(Str(d) + " " + Str(r) + " (" + Str(want) + ") " + fen)
EndProcedure
T(#STARTFEN, 6, 119060324)
T("r3k2r/p1ppqpb1/bn2pnp1/3PN3/1p2P3/2N2Q1p/PPPBBPPP/R3K2R w KQkq - 0 1", 5, 193690690)
T("8/2p5/3p4/KP5r/1R3p1k/8/4P1P1/8 w - - 0 1", 7, 178633661)
T("r3k2r/Pppp1ppp/1b3nbN/nP6/BBP1P3/q4N2/Pp1P2PP/R2Q1RK1 w kq - 0 1", 5, 15833292)
T("rnbq1k1r/pp1Pbppp/2p5/8/2B5/8/PPP1NnPP/RNBQK2R w KQ - 1 8", 5, 89941194)
T("r4rk1/1pp1qppp/p1np1n2/2b1p1B1/2B1P1b1/P1NP1N2/1PP1QPPP/R4RK1 w - - 0 10", 5, 164075551)
PrintN("nodes/s " + Str(tot * 1000 / (ElapsedMilliseconds() - t0)))
Chess960 = 1
T("bqnb1rkr/pp3ppp/3ppn2/2p5/5P2/P2P4/NPP1P1PP/BQ1BNRKR w HFhf - 2 9", 5, 8146062)
T("2nnrbkr/p1qppppp/8/1ppb4/6PP/3PP3/PPP2P2/BQNNRBKR w HEhe - 1 9", 5, 16253601)
Chess960 = 0
Define i
For i = 0 To 3
  SetFen(@*s\p[0], StringField("r3k2r/p1ppqpb1/bn2pnp1/3PN3/1p2P3/2N2Q1p/PPPBBPPP/R3K2R w KQkq - 0 1|8/2p5/3p4/KP5r/1R3p1k/8/4P1P1/8 w - - 0 1|r3k2r/Pppp1ppp/1b3nbN/nP6/BBP1P3/q4N2/Pp1P2PP/R2Q1RK1 w kq - 0 1|" + #STARTFEN, i + 1, "|"))
  Verify(0, 2)
Next
PrintN("errors: " + Str(bad))
End bad

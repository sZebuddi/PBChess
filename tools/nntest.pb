; Random games: the incrementally updated network output must equal a full recompute. nntest <net>

#NONET = 1
EnableExplicit
XIncludeFile "../src/core.pbi"
XIncludeFile "../src/eval.pbi"
XIncludeFile "../src/search.pbi"
OpenConsole()

InitTables()

Define f = ReadFile(#PB_Any, ProgramParameter(0)), g, giPly, n, m, qRnd2.q = 987654321, a, b, giBad, iCnt, q, *t.ThreadT

*gpNet = AllocateMemory(SizeOf(NetT))
ReadData(f, *gpNet, SizeOf(NetT))

giNetOK = 1

iAllocTT(1)

SetThreads(1)

*t		= garr_Th(0)
*t\tt	= *gpTT
*t\ttn	= gqTTN

For g = 1 To 4000
	giChess960 = g & 1

	If giChess960
		iSetFen(@*t\pos[0], "bqnb1rkr/pp3ppp/3ppn2/2p5/5P2/P2P4/NPP1P1PP/BQ1BNRKR w HFhf - 2 9")
	ElseIf g % 4 = 0

		If iSetFen(@*t\pos[0], "r3k2r/Pppp1ppp/1b3nbN/nP6/BBP1P3/q4N2/Pp1P2PP/R2Q1RK1 w kq - 0 1") = 0
			PrintN("bad fen")
			End 2
		EndIf

	Else
		iSetFen(@*t\pos[0], #STARTFEN)
	EndIf

	*t\ok[0]	= 0
	*t\ok[1]	= 0

	For giPly = 0 To 119

		If qShr(qNextRnd(@qRnd2), 40) & 3 = 0                 ; lazy: only evaluate now and then
			a = iNnEval(*t, giPly)

			For q = 0 To (giPly * 2) + 1
				*t\ok[q] = 0
			Next

			AccRefresh(*t,	giPly,	0)
			AccRefresh(*t,	giPly,	1)

			b = iNnEval(*t, giPly)

			iCnt + 1

			If a <> b
				giBad + 1
			EndIf

		EndIf

		n = iGenMoves(@*t\pos[giPly], @*t\ss[giPly + #SSO]\l[0], 0, #GEN_ALL)

		If n = 0
			Break
		EndIf

		DoMove(*t, @*t\ss[giPly + #SSO], giPly, *t\ss[giPly + #SSO]\l[qShr(qNextRnd(@qRnd2), 33) % n]\m)
	Next

Next

PrintN("compared " + Str(iCnt) + ", different " + Str(giBad))
End giBad

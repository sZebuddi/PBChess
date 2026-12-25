; symtest <net> : colour-flipped positions must get the same score from both evaluations

#NONET = 1
EnableExplicit
XIncludeFile "../src/core.pbi"
XIncludeFile "../src/eval.pbi"
XIncludeFile "../src/search.pbi"


Procedure Flip(*p.PosT, *q.PosT)
	Protected s, iPc

	FillMemory(*q, SizeOf(PosT))
	FillMemory(@*q\b[0], 64, #EMPTY)

	For s = 0 To 63
		iPc = *p\b[s]

		If iPc <> #EMPTY
			iPc				= (iPc + 6) % 12
			*q\b[s ! 56]	= iPc
			TogglePiece(*q, iPc, s ! 56)
		EndIf

	Next

	*q\ksq[0]	= *p\ksq[1] ! 56
	*q\ksq[1]	= *p\ksq[0] ! 56
	*q\stm		= *p\stm ! 1
	*q\ep		= -1
	Finish(*q)
EndProcedure


OpenConsole()

InitTables()

InitHce()

Define f = ReadFile(#PB_Any, ProgramParameter(0)), g, giPly, n, qRnd2.q = 987654321, a, b, iH1, iH2, giBad, iBadh, iCnt, *t.ThreadT, q.PosT

*gpNet = AllocateMemory(SizeOf(NetT))
ReadData(f, *gpNet, SizeOf(NetT))

iAllocTT(1)

SetThreads(1)

*t		= garr_Th(0)
*t\tt	= *gpTT
*t\ttn	= gqTTN

For g = 1 To 2000
	iSetFen(@*t\pos[0], #STARTFEN)

	For giPly = 0 To 119
		AccRefresh(*t,	giPly,	0)
		AccRefresh(*t,	giPly,	1)

		a	= iNnEval(*t, giPly)
		iH1	= iHceEval(@*t\pos[giPly])

		Flip(@*t\pos[giPly], @q)

		CopyPos(@*t\pos[130], @q)

		AccRefresh(*t,	130,	0)
		AccRefresh(*t,	130,	1)

		b	= iNnEval(*t, 130)
		iH2	= iHceEval(@q)

		iCnt + 1

		If a <> b
			giBad + 1
		EndIf

		If iH1 <> iH2
			iBadh + 1

			If iBadh < 3
				PrintN(sGetFen(@*t\pos[giPly]) + " " + Str(iH1) + " " + Str(iH2))
			EndIf

		EndIf

		n = iGenMoves(@*t\pos[giPly], @*t\ss[giPly + #SSO]\l[0], 0, #GEN_ALL)

		If n = 0
			Break
		EndIf

		DoMove(*t, @*t\ss[giPly + #SSO], giPly, *t\ss[giPly + #SSO]\l[qShr(qNextRnd(@qRnd2), 33) % n]\m)
	Next

Next

PrintN("positions " + Str(iCnt) + ", network asymmetric " + Str(giBad) + ", hand-written asymmetric " + Str(iBadh))
End giBad + iBadh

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

Global giPairs = Val(ProgramParameter(4)), giConc = Val(ProgramParameter(5)), gsGo.s = ProgramParameter(6), gsOpts.s = ProgramParameter(7), gqSeed.q = Val(ProgramParameter(8)), giMaxSec = Val(ProgramParameter(9)), giDead
Global Dim garr_Exe.s(1), Dim garr_Arg.s(1)
Global giNextPair, giMx = CreateMutex(), giW, giD, giL, giTL, giBad2, giTc, gqBase.q, gqInc.q, gqT0.q = ElapsedMilliseconds()
Global Dim garr_Pent(4)
Global gqQpcF.q, gqPlyTot.q

garr_Exe(0)	= ProgramParameter(0)
garr_Arg(0)	= ProgramParameter(1)
garr_Exe(1)	= ProgramParameter(2)
garr_Arg(1)	= ProgramParameter(3)

If garr_Arg(0) = "-"
	garr_Arg(0) = ""
EndIf

If garr_Arg(1) = "-"
	garr_Arg(1) = ""
EndIf

If gsOpts = "-"
	gsOpts = ""
EndIf

If Left(gsGo, 3) = "tc:"
	giTc	= 1
	gqBase	= Val(StringField(Mid(gsGo, 4), 1, "+"))
	gqInc	= Val(StringField(gsGo, 2, "+"))
EndIf

QueryPerformanceFrequency_(@gqQpcF)


Procedure.d dMs()
	Protected c.q

	QueryPerformanceCounter_(@c)
	ProcedureReturn c * 1000.0 / gqQpcF
EndProcedure


Procedure.s sWaitFor(iPrg, sWhat.s, *pScore.Integer)
	Protected l.s, p

	While ProgramRunning(iPrg) Or AvailableProgramOutput(iPrg)
		l	= ReadProgramString(iPrg)
		p	= FindString(l, " score ")

		If p And *pScore

			If StringField(Mid(l, p + 7), 1, " ") = "cp"
				*pScore\i	= Val(StringField(Mid(l, p + 7), 2, " "))
			Else
				*pScore\i	= 30000

				If Val(StringField(Mid(l, p + 7), 2, " ")) <= 0
					*pScore\i = -30000
				EndIf

			EndIf

		EndIf

		If Left(l, Len(sWhat)) = sWhat
			ProcedureReturn l
		EndIf

	Wend

	ProcedureReturn ""
EndProcedure


Procedure.i iStartEngine(i)
	Protected p = RunProgram(garr_Exe(i), garr_Arg(i), "", #PB_Program_Open | #PB_Program_Read | #PB_Program_Write | #PB_Program_Hide), k

	If p = 0
		PrintN("cannot start " + garr_Exe(i))
		End 1
	EndIf

	WriteProgramStringN(p, "uci")

	sWaitFor(p, "uciok", 0)

	For k = 1 To CountString(gsOpts, ";") + 1

		If gsOpts <> ""
			WriteProgramStringN(p, "setoption name " + StringField(StringField(gsOpts, k, ";"), 1, "=") + " value " + StringField(StringField(gsOpts, k, ";"), 2, "="))
		EndIf

	Next

	ProcedureReturn p
EndProcedure


Procedure.i iLegalCount(*p.PosT)
	Protected *l.Integer = iNeedMem(2048), n = iGenMoves(*p, *l, 0, #GEN_ALL)

	FreeMemory(*l)
	ProcedureReturn n
EndProcedure


; result for white: 2 win, 1 draw, 0 loss
Procedure.i iPlayGame(*h.HistT, iWp, iBp, sOpening.s, iSide0)
	Protected Dim arr_Pr(1), Dim arr_Clk.d(1)
	Protected sMv.s = sOpening, i, n, m, iSc, iRes = -1, iDr, iWw, l.s, t.d, c, k

	arr_Pr(0)	= iWp
	arr_Pr(1)	= iBp
	arr_Clk(0)	= gqBase
	arr_Clk(1)	= gqBase

	iSetFen(@*h\p[0], #STARTFEN)

	*h\keys[0] = *h\p[0]\key

	For i = 1 To CountString(sOpening, " ") + 1
		m = iParseMove(@*h\p[0], StringField(sOpening, i, " "))
		MakeMove(@*h\p[0], @*h\p[1], m)

		CopyPos(@*h\p[0], @*h\p[1])

		n + 1
		*h\keys[n] = *h\p[0]\key
	Next

	For i = 0 To 1
		WriteProgramStringN(arr_Pr(i),	"ucinewgame")
		WriteProgramStringN(arr_Pr(i),	"isready")

		sWaitFor(arr_Pr(i), "readyok", 0)
	Next

	Repeat
		c = *h\p[0]\stm

		If iLegalCount(@*h\p[0]) = 0
			iRes = 1

			If *h\p[0]\checkers
				iRes = c * 2
			EndIf

			Break
		EndIf

		k = 0

		For i = 4 To iIMin(n, *h\p[0]\fifty) Step 2

			If *h\keys[n - i] = *h\p[0]\key
				k + 1
			EndIf

		Next

		If k >= 2 Or *h\p[0]\fifty >= 100 Or iInsufficientMaterial(@*h\p[0]) Or n > 600
			iRes = 1
			Break
		EndIf

		WriteProgramStringN(arr_Pr(c), "position startpos moves " + sMv)

		t = dMs()

		If giTc
			WriteProgramStringN(arr_Pr(c), "go wtime " + Str(arr_Clk(0)) + " btime " + Str(arr_Clk(1)) + " winc " + Str(gqInc) + " binc " + Str(gqInc))
		Else
			WriteProgramStringN(arr_Pr(c), gsGo)
		EndIf

		l	= sWaitFor(arr_Pr(c), "bestmove", @iSc)
		t	= dMs() - t

		If giTc
			arr_Clk(c) - t

			If arr_Clk(c) < 0
				LockMutex(giMx)

				giTL + 1

				UnlockMutex(giMx)

				iRes = c * 2
				Break
			EndIf

			arr_Clk(c) + gqInc
		EndIf

		m = iParseMove(@*h\p[0], StringField(l, 2, " "))

		If m = 0 And ProgramRunning(arr_Pr(c)) = 0
			LockMutex(giMx)

			If giDead = 0
				PrintN("engine " + Str(c ! iSide0) + " stopped running (exit code " + Str(ProgramExitCode(arr_Pr(c))) + "), match aborted. Position: " + sGetFen(@*h\p[0]) + " moves " + sMv)
			EndIf

			giDead = 1

			UnlockMutex(giMx)
			ProcedureReturn 0
		EndIf

		If m = 0
			LockMutex(giMx)

			giBad2 + 1

			PrintN("BAD MOVE [" + l + "] by engine " + Str(c ! iSide0) + " running " + Str(ProgramRunning(arr_Pr(c))) + " exit " + Hex(ProgramExitCode(arr_Pr(c)), #PB_Long) + " in " + sGetFen(@*h\p[0]) + " moves " + sMv)

			UnlockMutex(giMx)

			iRes = c * 2
			Break
		EndIf

		sMv + " " + StringField(l, 2, " ")

		MakeMove(@*h\p[0], @*h\p[1], m)

		CopyPos(@*h\p[0], @*h\p[1])

		n + 1
		*h\keys[n] = *h\p[0]\key

		If c
			iSc = -iSc
		EndIf

		If iSc > 800
			iWw	= iIMax(iWw, 0) + 1
		ElseIf iSc < -800
			iWw	= iIMin(iWw, 0) - 1
		Else
			iWw	= 0
		EndIf

		If n > 80 And iSc > -6 And iSc < 6
			iDr + 1
		Else
			iDr = 0
		EndIf

		If iWw >= 8
			iRes	= 2
			Break
		ElseIf iWw <= -8
			iRes	= 0
			Break
		ElseIf iDr >= 14
			iRes	= 1
			Break
		EndIf

	ForEver

	LockMutex(giMx)

	gqPlyTot + n

	UnlockMutex(giMx)
	ProcedureReturn iRes
EndProcedure


Procedure.s sReport()
	Protected n = giW + giD + giL, s.d, e.d, v.d, i, iNp, dErr.d

	If n = 0
		ProcedureReturn ""
	EndIf

	s = (giW + (giD / 2.0)) / n

	For i = 0 To 4
		iNp + garr_Pent(i)
	Next

	For i = 0 To 4
		v + (garr_Pent(i) * Pow((i / 4.0) - s, 2))
	Next

	If iNp
		v = Sqr(v / iNp / iNp)
	EndIf

	If s > 0.001 And s < 0.999
		e		= -400 * Log10((1 / s) - 1)
		dErr	= 1.96 * v * 400 / (Log(10) * s * (1 - s))
	Else
		e		= (s - 0.5) * 9998
	EndIf

	ProcedureReturn "games " + Str(n) + "  +" + Str(giW) + " =" + Str(giD) + " -" + Str(giL) + "  score " + StrD(s * 100, 1) + "%  Elo " + StrD(e, 1) + " +/- " + StrD(dErr, 1) + "  timeouts " + Str(giTL) + "  illegal " + Str(giBad2) + "  plies/game " + Str(gqPlyTot / n) + "  " + Str((ElapsedMilliseconds() - gqT0) / 1000) + "s"
EndProcedure


Procedure MatchThread(*w.WorkerT)
	Protected *h.HistT = iNeedMem(SizeOf(HistT)), a = iStartEngine(0), b = iStartEngine(1), k, qRnd.q, i, m, sOp.s, n, *l.MoveArr = iNeedMem(4096), iR1, iR2, iOk, iMat

	Repeat
		LockMutex(giMx)

		k = giNextPair

		giNextPair + 1

		UnlockMutex(giMx)

		If k >= giPairs Or giDead Or (giMaxSec And ElapsedMilliseconds() - gqT0 > giMaxSec * 1000)
			Break
		EndIf

		qRnd = (k + 1 + (gqSeed * 100003)) * 7046029254386353131

		For i = 0 To 9
			qNextRnd(@qRnd)
		Next

		Repeat                                               ; random 8-ply opening without a big material swing
			iSetFen(@*h\p[0], #STARTFEN)

			sOp	= ""
			iOk	= 1

			For i = 1 To 8
				n = iGenMoves(@*h\p[0], *l, 0, #GEN_ALL)

				If n = 0
					iOk = 0
					Break
				EndIf

				m = *l\i[qShr(qNextRnd(@qRnd), 33) % n]\m

				If sOp <> ""
					sOp + " "
				EndIf

				sOp + sMoveStr(@*h\p[0], m)

				MakeMove(@*h\p[0], @*h\p[1], m)

				CopyPos(@*h\p[0], @*h\p[1])
			Next

			If iOk
				iMat = iPopc(*h\p[0]\c[0]) - iPopc(*h\p[0]\c[1])

				If iMat Or iLegalCount(@*h\p[0]) = 0 Or *h\p[0]\checkers
					iOk = 0
				EndIf

				n = iGenMoves(@*h\p[0], *l, 0, #GEN_NOISY)

				If n > 1
					iOk = 0
				EndIf

			EndIf

		Until iOk

		iR1	= iPlayGame(*h, a, b, sOp, 0)
		iR2	= 2 - iPlayGame(*h, b, a, sOp, 1)

		If giDead
			Break
		EndIf

		LockMutex(giMx)

		For i = 0 To 1

			If i
				iR1 = iR2
			Else
				garr_Pent(iR1 + iR2) + 1
			EndIf

			Select iR1

				Case 2
					giW + 1

				Case 1
					giD + 1

				Default
					giL + 1

			EndSelect

		Next

		UnlockMutex(giMx)
	ForEver

	WriteProgramStringN(a,	"quit")
	WriteProgramStringN(b,	"quit")

	WaitProgram(a,	2000)
	WaitProgram(b,	2000)

	FreeMemory(*h)
	FreeMemory(*l)
EndProcedure


OpenConsole()

InitTables()

Define i
Define Dim arr_Ws.WorkerT(63)

For i = 0 To giConc - 1
	arr_Ws(i)\id		= i
	arr_Ws(i)\thread	= CreateThread(@MatchThread(), @arr_Ws(i))
Next

For i = 0 To giConc - 1
	WaitThread(arr_Ws(i)\thread)
Next

PrintN(sReport())
End

; ============================================================================
;  uci.pbi - UCI protocol front end
; ============================================================================

#NAME = "PBChess 1.1"

Global giMainThread.i, giOptHash.i = 64


Procedure StopSearch()

	If giMainThread
		giStopFlag		= 1
		giPondering		= 0
		gstLim\infinite	= 0

		WaitThread(giMainThread)

		giMainThread = 0
	EndIf

EndProcedure


Procedure SyncThreads()                              ; give every helper the root position
	Protected i, *a.ThreadT = garr_Th(0), *t.ThreadT

	For i = 0 To giOptThreads - 1
		*t			= garr_Th(i)
		*t\tt		= *gpTT
		*t\ttn		= gqTTN
		*t\nodes	= 0

		If i
			CopyPos(@*t\pos[0], @*a\pos[0])

			*t\base	= *a\base
			CopyMemory(@*a\keys[0], @*t\keys[0], (*a\base + 1) * 8)
			*t\nrm	= *a\nrm
			CopyMemory(@*a\rm[0], @*t\rm[0], iIMax(*a\nrm, 1) * SizeOf(RootMove))
		EndIf

	Next

EndProcedure


Procedure NewGame()
	Protected i

	FillMemory(*gpTT, gqTTN * 64)

	For i = 0 To giOptThreads - 1
		ClearThread(garr_Th(i))
	Next

EndProcedure


Procedure.i iCmdPosition(s.s)
	Protected *t.ThreadT = garr_Th(0), i, sMv.s, m, sFen.s, n, q.PosT

	i = FindString(s, " moves")

	If i
		sMv	= Trim(Mid(s, i + 6))
		s	= Left(s, i - 1)
	EndIf

	s = Trim(s)

	If Left(s, 3) = "fen"
		sFen	= Trim(Mid(s, 4))
	Else
		sFen	= #STARTFEN
	EndIf

	If iSetFen(@q, sFen) = 0
		Out("info string invalid position, ignored")

		iSetFen(@*t\pos[0], #STARTFEN)

		*t\base		= 0
		*t\keys[0]	= *t\pos[0]\key
		ProcedureReturn 0
	EndIf

	CopyPos(@*t\pos[0], @q)

	*t\base		= 0
	*t\keys[0]	= *t\pos[0]\key
	n			= CountString(sMv, " ") + 1

	If sMv <> ""

		For i = 1 To n
			s = StringField(sMv, i, " ")

			If s = ""
				Continue
			EndIf

			m = iParseMove(@*t\pos[0], s)

			If m = 0
				Out("info string illegal move " + s)
				Break
			EndIf

			PlayRoot(*t, m)
		Next

	EndIf

	ProcedureReturn 1
EndProcedure


Procedure CmdGo(s.s)
	Protected i, n, w.s, v.q, *t.ThreadT = garr_Th(0), iUs, qTm.q, qInc.q, iMtg, sFilter.s, qAvail.q, q.LimitsT

	StopSearch()

	CopyMemory(@q, @gstLim, SizeOf(LimitsT))

	giPondering	= 0
	gqSoftT		= 0
	gqHardT		= 0
	gqStartT	= qNowMs()
	n			= CountString(s, " ") + 1
	i			= 1

	While i <= n
		w	= StringField(s, i, " ")
		v	= Val(StringField(s, i + 1, " "))

		Select w

			Case "infinite" : gstLim\infinite = 1

			Case "ponder" : giPondering = 1

			Case "wtime"
				gstLim\t[0]		= v
				gstLim\timed	= 1

				i + 1

			Case "btime"
				gstLim\t[1]		= v
				gstLim\timed	= 1

				i + 1

			Case "winc"
				gstLim\inc[0] = v

				i + 1

			Case "binc"
				gstLim\inc[1] = v

				i + 1

			Case "movestogo"
				gstLim\mtg = v

				i + 1

			Case "depth"
				gstLim\depth = iIMax(v, 1)

				i + 1

			Case "nodes"
				gstLim\nodes = iIMax(v, 1)

				i + 1

			Case "mate"
				gstLim\mate = v

				i + 1

			Case "movetime"
				gstLim\movetime = iIMax(v, 1)

				i + 1

			Case "searchmoves"
				sFilter = " "

				While i < n
					w = StringField(s, i + 1, " ")

					If Len(w) < 4 Or FindString("abcdefgh", Left(w, 1)) = 0 Or FindString("12345678", Mid(w, 2, 1)) = 0
						Break
					EndIf

					sFilter + LCase(w) + " "

					i + 1
				Wend

		EndSelect

		i + 1
	Wend

	iUs = *t\pos[0]\stm

	If gstLim\movetime
		gqHardT	= iIMax(gstLim\movetime - iIMin(giOptOverhead, gstLim\movetime / 4), 1)
	ElseIf gstLim\timed
		qTm		= gstLim\t[iUs]
		qInc	= gstLim\inc[iUs]
		iMtg	= gstLim\mtg
		qAvail	= iIMax(qTm - giOptOverhead, 1)

		If iMtg > 0
			iMtg	= iIMin(iMtg, 40)
			gqSoftT	= (qAvail / iMtg) + (qInc * 3 / 4)

			If iMtg = 1
				gqHardT	= qAvail * 9 / 10
			Else
				gqHardT	= iIMin(qAvail * 6 / 10, gqSoftT * 5)
			EndIf

		Else
			gqSoftT	= (qAvail / 24) + (qInc * 3 / 4)
			gqHardT	= iIMin(qAvail * 45 / 100, gqSoftT * 5)
		EndIf

		gqHardT	= iIMax(gqHardT,							1)
		gqSoftT	= iIMax(iIMin(gqSoftT, gqHardT * 8 / 10),	1)
	EndIf

	*t\nodeLimit = gstLim\nodes
	iRootMoves(*t, sFilter)

	If sFilter <> "" And *t\nrm = 0
		iRootMoves(*t, "")
	EndIf

	giTTGen = (giTTGen + 1) & 31

	SyncThreads()

	giStopFlag		= 0
	giMainThread	= CreateThread(@MainSearch(), *t)
EndProcedure


Procedure CmdSetOption(s.s)
	Protected i = FindString(LCase(s), " value "), sName.s, v.s, n

	If i
		v	= Trim(Mid(s, i + 7))
		s	= Left(s, i - 1)
	EndIf

	sName	= LCase(Trim(ReplaceString(s, "name ", "", #PB_String_NoCase, 1, 1)))
	n		= Val(v)

	Select sName

		Case "hash"
			giOptHash	= iClamp(n, 1, 32768)
			n			= iAllocTT(giOptHash)

			If n <> giOptHash
				Out("info string only " + Str(n) + " MB hash available")
			EndIf

		Case "threads" : SetThreads(iClamp(n, 1, 256))

		Case "multipv" : giOptMultiPV = iClamp(n, 1, 218)

		Case "move overhead" : giOptOverhead = iClamp(n, 0, 5000)

		Case "uci_chess960" : giChess960 = Bool(LCase(v) = "true")

		Case "uci_showwdl" : giOptWDL = Bool(LCase(v) = "true")

		Case "clear hash" : FillMemory(*gpTT, gqTTN * 64)

		Case "ponder", "uci_analysemode", "uci_opponent"  ; accepted, nothing to change

		Default : Out("info string unknown option " + sName)

	EndSelect

EndProcedure


Procedure Bench(iDepth.i)
	Protected i, f.s, n.q, qT0.q = qNowMs()

	Restore BenchPos

	Read.s f

	NewGame()

	While f <> ""
		iCmdPosition("fen " + f)

		CmdGo("depth " + Str(iDepth))

		WaitThread(giMainThread)

		giMainThread = 0

		n + qTotalNodes()

		Read.s f
	Wend

	qT0 = iIMax(qNowMs() - qT0, 1)
	Out("bench nodes " + Str(n) + " time " + Str(qT0) + " nps " + Str(n * 1000 / qT0))
EndProcedure


Procedure.i iDoCommand(l.s)                           ; returns 0 on quit
	Protected c.s, r.s, *t.ThreadT = garr_Th(0)

	l = Trim(ReplaceString(ReplaceString(l, #TAB$, " "), #CR$, ""))

	While FindString(l, "  ")
		l = ReplaceString(l, "  ", " ")
	Wend

	c	= StringField(l, 1, " ")
	r	= Trim(Mid(l, Len(c) + 1))

	Select c

		Case "uci"
			Out("id name " + #NAME)
			Out("id author ZebnClaude")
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

		Case "ucinewgame"
			StopSearch()

			NewGame()

		Case "position"
			StopSearch()

			iCmdPosition(r)

		Case "go" : CmdGo(r)

		Case "stop" : StopSearch()

		Case "ponderhit"
			gqStartT	= qNowMs()
			giPondering	= 0

		Case "setoption"
			StopSearch()

			CmdSetOption(r)

		Case "debug", "register", ""

		Case "quit"
			StopSearch()
			ProcedureReturn 0

		Case "d" : Out(sGetFen(@*t\pos[0]))

		Case "eval"
			StopSearch()

			*t\ok[0]	= 0
			*t\ok[1]	= 0
			Out("eval " + Str(iEvaluate(*t, 0)) + " (side to move), network " + Str(giNetOK))

		Case "bench"
			StopSearch()

			If Val(r)
				Bench(Val(r))
			Else
				Bench(12)
			EndIf

		Case "wait"

			If giMainThread
				WaitThread(giMainThread)

				giMainThread = 0
			EndIf    ; for scripts

		Default : Out("info string unknown command " + c)

	EndSelect

	ProcedureReturn 1
EndProcedure


Procedure UciLoop()
	Protected l.s, h = GetStdHandle_(#STD_INPUT_HANDLE), lGot.l, aBuf.a, *b.Integer = iNeedMem(65536), n, iCap = 65536

	; reads stdin byte by byte through a buffer: works the same for a console and a pipe, and sees end of file

	Protected *pIn.Integer = iNeedMem(65536), i

	Repeat

		If ReadFile_(h, *pIn, 65536, @lGot, 0) = 0 Or lGot = 0
			Break
		EndIf

		For i = 0 To lGot - 1
			aBuf = PeekA(*pIn + i)

			If aBuf = 10
				l	= PeekS(*b, n, #PB_Ascii)
				n	= 0

				If iDoCommand(l) = 0
					FreeMemory(*pIn)
					FreeMemory(*b)
					ProcedureReturn
				EndIf

			Else

				If n >= iCap
					iCap * 2
					*b = iNeedMem(iCap, *b)
				EndIf

				PokeA(*b + n, aBuf)

				n + 1
			EndIf

		Next

	ForEver

	If n
		iDoCommand(PeekS(*b, n, #PB_Ascii))
	EndIf

	If giMainThread And gstLim\infinite = 0 And giPondering = 0
		WaitThread(giMainThread)

		giMainThread = 0
	EndIf

	FreeMemory(*pIn)
	FreeMemory(*b)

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

; ============================================================================
;  ucitest.pb - drives an engine through the UCI protocol and checks its answers
;  ucitest <engine.exe> [engine arguments]
; ============================================================================
EnableExplicit
Global giPrg, giFails, gsLast.s, giLines, giMinGap


Procedure Ok(sName.s, iGood)

	If iGood
		PrintN("ok   " + sName)
	Else
		PrintN("FAIL " + sName + "   last line: " + gsLast)

		giFails + 1
	EndIf

EndProcedure


Procedure Tell(s.s)
	WriteProgramStringN(giPrg, s)
EndProcedure


Procedure.s sWait(sWhat.s, iMs = 5000)                  ; first line starting with what, "" on timeout
	Protected t.q = ElapsedMilliseconds(), l.s

	giLines = 0

	While ElapsedMilliseconds() - t < iMs

		If AvailableProgramOutput(giPrg)
			l		= ReadProgramString(giPrg)
			gsLast	= l

			giLines + 1

			If Left(l, Len(sWhat)) = sWhat
				ProcedureReturn l
			EndIf

		ElseIf ProgramRunning(giPrg) = 0
			ProcedureReturn ""
		Else
			Delay(1)
		EndIf

	Wend

	ProcedureReturn ""
EndProcedure


Procedure Quiet(iMs)                                  ; no bestmove may arrive in this time
	ProcedureReturn Bool(sWait("bestmove", iMs) = "")
EndProcedure


Procedure Best(sName.s, sPos.s, sGo.s, sWant.s, iMs = 5000)
	Tell("position " + sPos)
	Tell(sGo)

	Protected b.s = sWait("bestmove", iMs)

	Ok(sName + " -> " + b, Bool(b <> "" And (sWant = "" Or FindString(" " + sWant + " ", " " + StringField(b, 2, " ") + " "))))
EndProcedure


OpenConsole()

Define t.q, i, s.s, a.s

For i = 1 To CountProgramParameters() - 1
	a + ProgramParameter(i) + " "
Next

giPrg = RunProgram(ProgramParameter(0), a, "", #PB_Program_Open | #PB_Program_Read | #PB_Program_Write | #PB_Program_Hide)

If giPrg = 0
	PrintN("cannot start engine")
	End 1
EndIf

Tell("uci")

Ok("uci / uciok", Bool(sWait("uciok") <> ""))

Tell("setoption name Hash value 32")
Tell("isready")

Ok("isready", Bool(sWait("readyok") <> ""))

Tell("ucinewgame")
Tell("isready")

Ok("ucinewgame", Bool(sWait("readyok") <> ""))

Best("depth",	"startpos",							"go depth 10",		"")
Best("nodes",	"startpos moves e2e4 e7e5 g1f3",	"go nodes 20000",	"")

t = ElapsedMilliseconds()

Best("movetime 300", "startpos", "go movetime 300", "")

t = ElapsedMilliseconds() - t
Ok("movetime kept: " + Str(t) + " ms", Bool(t <= 330))

Best("mate in 1",			"fen 6k1/5ppp/8/8/8/8/5PPP/3R2K1 w - - 0 1",						"go depth 5",					"d1d8")
Best("mate search",			"fen 2rr3k/pp3pp1/1nnqbN1p/3pN3/2pP4/2P3Q1/PPB4P/R4RK1 w - - 0 1",	"go mate 2",					"g3g6")
Best("promotion",			"fen 8/P6k/8/8/8/8/7K/8 w - - 0 1",									"go depth 16",					"a7a8q a7a8r")
Best("en passant is known",	"startpos moves e2e4 a7a6 e4e5 d7d5",								"go searchmoves e5d6 depth 4",	"e5d6")
Best("castling move text",	"fen 4k3/8/8/8/8/8/8/4K2R w K - 0 1",								"go searchmoves e1g1 depth 4",	"e1g1")
Best("checkmated",			"fen 7k/6Q1/6K1/8/8/8/8/8 b - - 0 1",								"go depth 3",					"0000")
Best("stalemated",			"fen k7/2Q5/2K5/8/8/8/8/8 b - - 0 1",								"go depth 3",					"0000")
Best("very low clock",	"startpos",	"go wtime 5 btime 5",					"",	500)
Best("one move to go",	"startpos",	"go wtime 400 btime 400 movestogo 1",	"",	420)

Tell("position startpos")
Tell("go infinite")

Ok("infinite keeps thinking", Quiet(400))

Tell("isready")

Ok("isready while thinking", Bool(sWait("readyok", 200) <> ""))

t = ElapsedMilliseconds()

Tell("stop")

s = sWait("bestmove", 500)
Ok("stop after " + Str(ElapsedMilliseconds() - t) + " ms", Bool(s <> ""))

Tell("position fen 6k1/5ppp/8/8/8/8/5PPP/3R2K1 w - - 0 1")
Tell("go infinite")

Ok("infinite holds the answer when the search is exhausted", Quiet(1500))

Tell("stop")

Ok("then stop", Bool(sWait("bestmove", 500) <> ""))

Tell("position startpos moves e2e4 e7e5")
Tell("go ponder wtime 1000 btime 1000")

Ok("ponder does not answer", Quiet(1300))

Tell("ponderhit")

Ok("ponderhit", Bool(sWait("bestmove", 1000) <> ""))

Tell("go ponder wtime 1000 btime 1000")

Delay(100)

Tell("stop")

Ok("ponder miss (stop)", Bool(sWait("bestmove", 500) <> ""))

Tell("setoption name MultiPV value 3")
Tell("position startpos")
Tell("go depth 8")

s = ""

Repeat
	i = Bool(sWait("", 3000) <> "")

	If FindString(gsLast, "multipv 3 ")
		s = "y"
	EndIf

Until i = 0 Or Left(gsLast, 8) = "bestmove"

Ok("MultiPV", Bool(s = "y"))

Tell("setoption name MultiPV value 1")
Tell("setoption name Threads value 4")

Best("4 threads", "startpos", "go movetime 300", "")

For i = 1 To 40
	Tell("position startpos moves e2e4")
	Tell("go movetime 5")

	If sWait("bestmove", 1000) = ""
		Break
	EndIf

Next

Ok("40 quick searches with 4 threads", Bool(i = 41))

For i = 1 To 40
	Tell("go infinite")
	Tell("stop")

	If sWait("bestmove", 1000) = ""
		Break
	EndIf

Next

Ok("40 immediate stops", Bool(i = 41))

Tell("setoption name Threads value 1")
Tell("setoption name UCI_ShowWDL value true")
Tell("position startpos")
Tell("go depth 6")

s = ""

Repeat
	i = Bool(sWait("", 3000) <> "")

	If FindString(gsLast, " wdl ")
		s = "y"
	EndIf

Until i = 0 Or Left(gsLast, 8) = "bestmove"

Ok("UCI_ShowWDL", Bool(s = "y"))

Tell("setoption name UCI_Chess960 value true")

Best("Chess960 castling is king takes rook", "fen 4k3/8/8/8/8/8/8/1K4R1 w G - 0 1", "go searchmoves b1g1 depth 4", "b1g1")

Tell("setoption name UCI_Chess960 value false")
Tell("nonsense")
Tell("position fen 8/8/8/8 w - - 0 1")
Tell("position startpos moves e2e5")
Tell("isready")

Ok("bad input survives", Bool(sWait("readyok", 500) <> ""))

s = ""

For i = 1 To 200
	s + " g1f3 g8f6 f3g1 f6g8"
Next

Best("800 move history", "startpos moves" + s, "go depth 4", "")

Tell("go infinite")
Tell("quit")

Ok("quit while thinking", WaitProgram(giPrg, 1000))

PrintN("failures: " + Str(giFails))

If ProgramRunning(giPrg)
	KillProgram(giPrg)
EndIf

End giFails

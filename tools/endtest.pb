; endtest <engine> <nodes per move> <positions> <parallel> : wins random basic endings against itself?  Counts mates, 50-move and other draws
EnableExplicit
XIncludeFile "../src/core.pbi"
Global gsEng.s = ProgramParameter(0), giMs = Val(ProgramParameter(1)), giNum = Val(ProgramParameter(2)), giPar = Val(ProgramParameter(3)), giMx = CreateMutex(), giNxt, giMates, giFifty, giOther, giPlies, gsPcs.s, gsWhy.s
Global Dim garr_Fen.s(1000)


Procedure.s sBest(iPrg)
	Protected l.s

	While ProgramRunning(iPrg)
		l = ReadProgramString(iPrg)

		If Left(l, 9) = "bestmove "
			ProcedureReturn StringField(l, 2, " ")
		EndIf

	Wend

EndProcedure


Procedure Work(iDummy2)
	Protected iPrg			= RunProgram(gsEng, "", "", #PB_Program_Open | #PB_Program_Read | #PB_Program_Write | #PB_Program_Hide), g, sMv.s, b.s, n, i, m, iPly, r, k, c
	Protected *l.MoveArr	= iNeedMem(4096), p.PosT, q.PosT, Dim arr_Keys.q(1000)

	Repeat
		LockMutex(giMx)

		g = giNxt

		giNxt + 1

		UnlockMutex(giMx)

		If g >= giNum
			Break
		EndIf

		iSetFen(@p, garr_Fen(g))

		sMv	= ""
		r	= 0

		WriteProgramStringN(iPrg, "ucinewgame")

		For iPly = 0 To 400
			arr_Keys(iPly)	= p\key
			n				= iGenMoves(@p, *l, 0, #GEN_ALL)

			If n = 0
				r = 3

				If p\checkers
					r = 1
				EndIf

				Break
			EndIf

			If p\fifty >= 100
				r = 2
				Break
			EndIf

			If iPopc(p\c[0] | p\c[1]) < 3
				r = 3
				Break
			EndIf

			c = 0

			For k = 0 To iPly - 1

				If arr_Keys(k) = p\key
					c + 1
				EndIf

			Next

			If c >= 2
				r = 4
				Break
			EndIf

			WriteProgramStringN(iPrg, "position fen "	+ garr_Fen(g)	+ sMv)
			WriteProgramStringN(iPrg, "go nodes "		+ Str(giMs))

			b	= sBest(iPrg)
			m	= 0

			For i = 0 To n - 1

				If sMoveStr(@p, *l\i[i]\m) = b
					m = *l\i[i]\m
					Break
				EndIf

			Next

			If m = 0
				r = 5
				Break
			EndIf

			If sMv = ""
				sMv = " moves"
			EndIf

			sMv + " " + b

			MakeMove(@p, @q, m)

			CopyPos(@p, @q)
		Next

		LockMutex(giMx)

		If r = 1
			giMates + 1

			giPlies + iPly
		ElseIf r = 2
			giFifty + 1
		Else
			giOther + 1

			gsWhy + " " + Str(r) + ":" + sGetFen(@p)
		EndIf

		UnlockMutex(giMx)
	ForEver

	WriteProgramStringN(iPrg, "quit")

	FreeMemory(*l)
EndProcedure


OpenConsole()

InitTables()

Define e, g, i, s, qRnd2.q = 4242424242, p.PosT, f.s, x, y, iEm, *l = iNeedMem(4096)
Define Dim garr_Th(64), Dim b.s(63)

For e = 1 To 6
	gsPcs	= StringField("KQk KRk KBBk KBNk KPPk KRPkr", e, " ")
	g		= 0
	giNxt	= 0
	giMates	= 0
	giFifty	= 0
	giOther	= 0
	giPlies	= 0
	gsWhy	= ""

	While g < giNum

		For i = 0 To 63
			b(i) = ""
		Next

		For i = 1 To Len(gsPcs)

			Repeat
				s = qShr(qNextRnd(@qRnd2), 33) & 63

				If Mid(gsPcs, i, 1) = "P"
					s = 32 + (s & 15)

					If gsPcs = "KPPk"
						s - 16
					EndIf

				EndIf

			Until b(s) = ""

			b(s) = Mid(gsPcs, i, 1)
		Next

		f = ""

		For y = 7 To 0 Step -1
			iEm = 0

			For x = 0 To 7

				If b(y * 8 + x) = ""
					iEm + 1
				Else

					If iEm
						f + Str(iEm)

						iEm = 0
					EndIf

					f + b(y * 8 + x)
				EndIf

			Next

			If iEm
				f + Str(iEm)
			EndIf

			If y
				f + "/"
			EndIf

		Next

		f + " w - - 0 1"

		If gsPcs = "KBBk"                                  ; needs bishops on both colours
			x = 0

			For i = 0 To 63

				If b(i) = "B"
					x + ((i + (i >> 3)) & 1)
				EndIf

			Next

			If x <> 1
				Continue
			EndIf

		EndIf

		If iSetFen(@p, f) = 0
			Continue
		EndIf

		If iGenMoves(@p, *l, 0, #GEN_ALL) = 0
			Continue
		EndIf

		garr_Fen(g) = f

		g + 1
	Wend

	For i = 1 To giPar
		garr_Th(i) = CreateThread(@Work(), 0)
	Next

	For i = 1 To giPar
		WaitThread(garr_Th(i))
	Next

	PrintN(LSet(gsPcs, 7) + "mate " + Str(giMates) + "  50-move draw " + Str(giFifty) + "  other " + Str(giOther) + "  average plies " + Str(giPlies / iIMax(giMates, 1)) + Left(gsWhy, 300))
Next

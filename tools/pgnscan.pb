; pgnscan <file.pgn> : one tab separated line per half move
; game, round, result, ply, side, move, mover, score written in the PGN, depth, pieces left (without pawns/kings), material (white-black), FEN before the move
EnableExplicit
XIncludeFile "../src/core.pbi"
OpenConsole()

InitTables()

Global p.PosT, q.PosT, *l.MoveArr = AllocateMemory(4096), giGame, gsRound.s, gsWhite.s, gsBlack.s, gsRes.s, giPly, gsOut.s, gsPend.s


Procedure.i iSan(s.s)                                 ; SAN -> move
	Protected n = iGenMoves(@p, *l, 0, #GEN_ALL), i, m, iPc = 0, iPromo = -1, f = -1, r = -1, t, k, c, iFl

	s = ReplaceString(ReplaceString(ReplaceString(ReplaceString(ReplaceString(s, "+", ""), "#", ""), "x", ""), "!", ""), "?", "")

	If Left(s, 3) = "O-O"
		iFl = #F_OO

		If Left(s, 5) = "O-O-O"
			iFl = #F_OOO
		EndIf

		For i = 0 To n - 1

			If *l\i[i]\m >> 12 = iFl
				ProcedureReturn *l\i[i]\m
			EndIf

		Next

		ProcedureReturn 0
	EndIf

	k = FindString(s, "=")

	If k
		iPromo	= FindString("NBRQ", Mid(s, k + 1, 1)) - 1
		s		= Left(s, k - 1)
	EndIf

	k = FindString("NBRQK", Left(s, 1))

	If k
		iPc	= k
		s	= Mid(s, 2)
	EndIf

	If Len(s) < 2
		ProcedureReturn 0
	EndIf

	t = Asc(Mid(s, Len(s) - 1, 1)) - 97 + ((Asc(Right(s, 1)) - 49) * 8)

	For i = 1 To Len(s) - 2
		c = Asc(Mid(s, i, 1))

		If c >= 97
			f	= c - 97
		Else
			r	= c - 49
		EndIf

	Next

	For i = 0 To n - 1
		m = *l\i[i]\m

		If (m >> 6) & 63 <> t Or p\b[m & 63] % 6 <> iPc
			Continue
		EndIf

		If f >= 0 And (m & 7) <> f
			Continue
		EndIf

		If r >= 0 And ((m & 63) >> 3) <> r
			Continue
		EndIf

		If m & $8000

			If (m >> 12) & 3 <> iPromo
				Continue
			EndIf

		EndIf

		ProcedureReturn m
	Next

	ProcedureReturn 0
EndProcedure


Procedure Flush()

	If gsPend <> ""
		PrintN(gsPend)

		gsPend = ""
	EndIf

EndProcedure


Procedure Movetext(s.s)
	Protected i = 1, w.s, c.s, m, k, e.s, iMat, j, a.s, b

	iSetFen(@p, #STARTFEN)

	giPly = 0

	While i <= Len(s)
		c = Mid(s, i, 1)

		If c = " "
			i + 1
			Continue
		EndIf

		If c = "{"
			k = FindString(s, "}", i)

			If k = 0
				Break
			EndIf

			a	= Mid(s, i + 1, k - i - 1)
			i	= k + 1
			j	= FindString(a, ")")                          ; score follows the closing bracket of the line

			If j
				a = Trim(Mid(a, j + 1))
			EndIf

			If gsPend <> "" And FindString(a, "/")
				e		= StringField(a,														1,		" ")
				gsPend	= ReplaceString(ReplaceString(gsPend, "<S>", StringField(e, 1, "/")),	"<D>",	StringField(e, 2, "/"))
			EndIf

			Continue
		EndIf

		k = FindString(s, " ", i)

		If k = 0
			k = Len(s) + 1
		EndIf

		j = FindString(s, "{", i)

		If j And j < k
			k = j
		EndIf

		w	= Mid(s, i, k - i)
		i	= k

		If Right(w, 1) = "." Or w = "*" Or w = "1-0" Or w = "0-1" Or w = "1/2-1/2"
			Continue
		EndIf

		m = iSan(w)

		If m = 0
			Flush()

			PrintN("# game " + Str(giGame) + " cannot read '" + w + "' at " + sGetFen(@p))
			Break
		EndIf

		Flush()

		iMat = 0

		For j = 0 To 4
			b = iPopc(p\t[j] & p\c[0]) - iPopc(p\t[j] & p\c[1])
			iMat + (b * Val(StringField("1 3 3 5 9", j + 1, " ")))
		Next

		a = gsWhite

		If p\stm
			a = gsBlack
		EndIf

		gsPend = Str(giGame) + #TAB$ + gsRound + #TAB$ + gsRes + #TAB$ + Str(giPly) + #TAB$ + Mid("wb", p\stm + 1, 1) + #TAB$ + w + #TAB$ + Left(a, 6) + #TAB$ + "<S>" + #TAB$ + "<D>" + #TAB$ + Str(iPopc(p\t[1] | p\t[2] | p\t[3] | p\t[4])) + #TAB$ + Str(iMat) + #TAB$ + sGetFen(@p)

		MakeMove(@p, @q, m)

		CopyPos(@p, @q)

		giPly + 1
	Wend

	Flush()
EndProcedure


Define f = ReadFile(#PB_Any, ProgramParameter(0), #PB_File_SharedRead), sLine2.s, sBody.s, sTag.s

If f = 0
	PrintN("cannot open file")
	End 1
EndIf

While Eof(f) = 0
	sLine2 = Trim(ReadString(f))

	If Left(sLine2, 1) = "["

		If sBody <> ""
			Movetext(sBody)

			sBody = ""
		EndIf

		sTag = StringField(sLine2, 2, Chr(34))

		Select Mid(StringField(sLine2, 1, " "), 2)

			Case "Event" : giGame + 1

			Case "Round" : gsRound = sTag

			Case "White" : gsWhite = sTag

			Case "Black" : gsBlack = sTag

			Case "Result" : gsRes = sTag

		EndSelect

	ElseIf sLine2 <> ""
		sBody + " " + sLine2
	EndIf

Wend

If sBody <> ""
	Movetext(sBody)
EndIf

End

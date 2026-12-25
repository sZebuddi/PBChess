; ============================================================================
;  datagen.pbi - self-play training data ("datagen" command)
;  32 byte records: occupancy, 32 piece nibbles, score (white), result (white 0/1/2), side to move
; ============================================================================
Structure TrainRec
	occ.q
	pcs.a[16]
	score.w
	res.a
	stm.a
	pad.l
EndStructure

Structure GenT
	*t.ThreadT
	id.i
	secs.i
	soft.i
	file.s
	count.q
	games.q
	thread.i
EndStructure


Procedure PackPos(*p.PosT, *r.TrainRec, iScore.i)
	Protected qBb.q = *p\c[0] | *p\c[1], i

	FillMemory(*r, SizeOf(TrainRec))

	*r\occ = qBb

	While qBb
		*r\pcs[i >> 1] = *r\pcs[i >> 1] | (*p\b[iLsb(qBb)] << ((i & 1) * 4))

		qBb & (qBb - 1)

		i + 1
	Wend

	*r\score	= iScore
	*r\stm		= *p\stm
EndProcedure


Global *gpSeeds.Integer, gqNSeeds.q	; endgame starting positions, taken from earlier games
Global *gpMids.Integer, gqNMids.q	; middlegames with both queens on


Procedure LoadSeeds(sFile.s)                          ; keeps balanced endgames (5-14 pieces) and middlegames with both queens (18-28)
	Protected f = ReadFile(#PB_Any, sFile, #PB_File_SharedRead), *m.Integer, *r.TrainRec, i.q, n.q, c, k, q

	If f = 0
		PrintN("cannot read " + sFile)
		End 1
	EndIf

	n	= Lof(f) / SizeOf(TrainRec)
	*m	= iNeedMem(Lof(f) + 64)
	ReadData(f, *m, Lof(f))

	CloseFile(f)

	*gpSeeds	= iNeedMem(((gqNSeeds + n) * SizeOf(TrainRec)) + 64,	*gpSeeds)
	*gpMids		= iNeedMem(((gqNMids + n) * SizeOf(TrainRec)) + 64,		*gpMids)

	For i = 0 To n - 1
		*r	= *m + (i * SizeOf(TrainRec))
		c	= iPopc(*r\occ)

		If c >= 5 And c <= 14 And *r\score < 300 And *r\score > -300
			CopyMemory(*r, *gpSeeds + (gqNSeeds * SizeOf(TrainRec)), SizeOf(TrainRec))

			gqNSeeds + 1
		ElseIf c >= 18 And c <= 28 And *r\score < 260 And *r\score > -260
			q = 0

			For k = 0 To c - 1

				Select (*r\pcs[k >> 1] >> ((k & 1) * 4)) & 15

					Case #Q : q | 1

					Case #Q + 6 : q | 2

				EndSelect

			Next

			If q = 3
				CopyMemory(*r, *gpMids + (gqNMids * SizeOf(TrainRec)), SizeOf(TrainRec))

				gqNMids + 1
			EndIf

		EndIf

	Next

	FreeMemory(*m)
EndProcedure


Procedure.s sRecFen(*r.TrainRec)
	Protected qBb.q = *r\occ, i, n, x, e, s.s
	Protected Dim arr_B.s(63)

	While qBb
		arr_B(iLsb(qBb)) = Mid("PNBRQKpnbrqk", ((*r\pcs[n >> 1] >> ((n & 1) * 4)) & 15) + 1, 1)

		qBb & (qBb - 1)

		n + 1
	Wend

	For i = 7 To 0 Step -1
		e = 0

		For x = 0 To 7

			If arr_B((i * 8) + x) = ""
				e + 1
			Else

				If e
					s + Str(e)

					e = 0
				EndIf

				s + arr_B((i * 8) + x)
			EndIf

		Next

		If e
			s + Str(e)
		EndIf

		If i
			s + "/"
		EndIf

	Next

	ProcedureReturn s + " " + Mid("wb", *r\stm + 1, 1) + " - - 0 1"
EndProcedure


Procedure PlayRoot(*t.ThreadT, m.i)                  ; advance the game
	MakeMove(@*t\pos[0], @*t\pos[1], m)

	CopyPos(@*t\pos[0], @*t\pos[1])

	If *t\pos[0]\fifty = 0
		*t\base = 0
	Else
		*t\base + 1
	EndIf

	*t\keys[*t\base] = *t\pos[0]\key
EndProcedure


Procedure.i iRootDraw(*t.ThreadT)
	Protected k = *t\base, i, c

	If *t\pos[0]\fifty >= 100 Or iInsufficientMaterial(@*t\pos[0])
		ProcedureReturn 1
	EndIf

	For i = 4 To iIMin(k, *t\pos[0]\fifty) Step 2

		If *t\keys[k - i] = *t\pos[0]\key
			c + 1
		EndIf

	Next

	ProcedureReturn Bool(c >= 2)
EndProcedure


Procedure GenThread(*g.GenT)
	Protected *t.ThreadT	= *g\t, f, qRnd.q, i, n, m, iSc, iRes, iPly, *pBuf.TrainRec, *r.TrainRec, iCnt2, iWins, iDraws, qTend.q, iWs, iEg, iMg, iKind
	Protected iMem			= iNeedMem((16384 * 64) + 64)

	*t\tt			= (iMem + 63) & ~63
	*t\ttn			= 16384
	*t\silent		= 2
	*t\softNodes	= *g\soft
	*t\nodeLimit	= *g\soft * 8
	*pBuf			= iNeedMem(1024 * SizeOf(TrainRec))

	QueryPerformanceCounter_(@qRnd)

	qRnd = qRnd * 7919 + (*g\id * 104729) + Date() * 31

	For i = 0 To 20
		qNextRnd(@qRnd)
	Next

	f = CreateFile(#PB_Any, *g\file)

	If f = 0
		PrintN("cannot write " + *g\file)
		End 1
	EndIf

	FileBuffersSize(f, 1 << 20)

	qTend = qNowMs() + (*g\secs * 1000)

	While qNowMs() < qTend
		iKind	= qShr(qNextRnd(@qRnd), 40) % 100
		iEg		= Bool(gqNSeeds And iKind < 20)	; endgame practice, played to the finish
		iMg		= Bool(gqNMids And iKind >= 60)	; middlegame practice with the queens on

		If iEg

			If iSetFen(@*t\pos[0], sRecFen(*gpSeeds + ((qShr(qNextRnd(@qRnd), 20) % gqNSeeds) * SizeOf(TrainRec)))) = 0
				Continue
			EndIf

		ElseIf iMg

			If iSetFen(@*t\pos[0], sRecFen(*gpMids + ((qShr(qNextRnd(@qRnd), 20) % gqNMids) * SizeOf(TrainRec)))) = 0
				Continue
			EndIf

		Else
			iSetFen(@*t\pos[0], #STARTFEN)
		EndIf

		*t\base		= 0
		*t\keys[0]	= *t\pos[0]\key
		n			= 7 + (qShr(qNextRnd(@qRnd), 40) & 1) + (qShr(qNextRnd(@qRnd), 40) & 1)

		If iEg Or iMg
			n = 1 + (qShr(qNextRnd(@qRnd), 40) & 1)
		EndIf

		For i = 1 To n

			If iRootMoves(*t, "") = 0
				Break
			EndIf

			PlayRoot(*t, *t\rm[qShr(qNextRnd(@qRnd), 33) % *t\nrm]\m)
		Next

		iCnt2	= 0
		iWins	= 0
		iDraws	= 0
		iPly	= 0
		iRes	= -1

		Repeat

			If iRootMoves(*t, "") = 0
				iRes = 1

				If *t\pos[0]\checkers
					iRes = *t\pos[0]\stm * 2
				EndIf

				Break
			EndIf

			If iRootDraw(*t)
				iRes = 1
				Break
			EndIf

			Iterate(*t)

			m	= *t\rm[0]\m
			iSc	= *t\bestScore
			iWs	= iSc

			If *t\pos[0]\stm
				iWs = -iSc
			EndIf

			If iPly = 0 And (iSc > 350 Or iSc < -350)
				Break
			EndIf

			If *t\pos[0]\checkers = 0 And IsNoisy(m) = 0 And iSc < 3000 And iSc > -3000 And iCnt2 < 1024 And (Abs(iWins) < 4 Or iPly % 6 = 0)
				PackPos(@*t\pos[0], *pBuf + (iCnt2 * SizeOf(TrainRec)), iWs)

				iCnt2 + 1
			EndIf

			If iWs > 2000
				iWins + 1
			ElseIf iWs < -2000
				iWins - 1
			Else
				iWins = 0
			EndIf

			If iEg = 0 And iPly > 80 And iWs < 8 And iWs > -8
				iDraws + 1
			Else
				iDraws = 0
			EndIf

			If (iWins >= 4 And iEg = 0) Or iSc >= #MATEIN And iWs > 0 Or iSc <= -#MATEIN And iWs > 0
				iRes = 2
				Break
			EndIf

			If (iWins <= -4 And iEg = 0) Or iSc >= #MATEIN Or iSc <= -#MATEIN
				iRes = 0
				Break
			EndIf

			If iDraws >= 10 Or iPly > 400
				iRes = 1

				If iWins >= 4
					iRes	= 2
				ElseIf iWins <= -4
					iRes	= 0
				EndIf

				Break
			EndIf

			PlayRoot(*t, m)

			iPly + 1
		ForEver

		giTTGen = (giTTGen + 1) & 31

		If iRes >= 0 And iCnt2

			For i = 0 To iCnt2 - 1
				*r		= *pBuf + (i * SizeOf(TrainRec))
				*r\res	= iRes
			Next

			WriteData(f, *pBuf, iCnt2 * SizeOf(TrainRec))

			*g\count	+ iCnt2
			*g\games	+ 1
		EndIf

	Wend

	CloseFile(f)

	FreeMemory(*pBuf)
	FreeMemory(iMem)
EndProcedure


Procedure DataGen(sName.s, iThreads.i, iSecs.i, iSoft.i)
	Protected i, n.q, qGm.q
	Protected Dim arr_G.GenT(iThreads)

	KeepAwake()   ; no standby while this runs

	For i = 0 To iThreads - 1
		arr_G(i)\t		= iNewThread(1)
		arr_G(i)\id		= i + 1
		arr_G(i)\secs	= iSecs
		arr_G(i)\soft	= iSoft
		arr_G(i)\file	= sName + "_" + Str(i) + ".bin"
		arr_G(i)\thread	= CreateThread(@GenThread(), @arr_G(i))
	Next

	For i = 0 To iThreads - 1
		WaitThread(arr_G(i)\thread)

		n + arr_G(i)\count

		qGm + arr_G(i)\games
	Next

	PrintN("datagen: " + Str(qGm) + " games, " + Str(n) + " positions")
EndProcedure

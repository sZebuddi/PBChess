; ============================================================================
;  core.pbi - board representation, attack tables, legal move generation, FEN
;  Needs the PureBasic C backend (pbcompilerc) and a CPU with AVX2 + BMI2.
; ============================================================================
CompilerIf #PB_Compiler_Backend <> #PB_Backend_C
	CompilerError "Compile this with the C backend (pbcompilerc.exe)."
CompilerEndIf

HeaderSection
	#pragma GCC target("avx2,bmi,bmi2,popcnt,lzcnt,fma")
	#pragma GCC optimize("O3")
	typedef short v16s __attribute__((vector_size(32),aligned(1),may_alias));
	typedef int   v8i  __attribute__((vector_size(32),aligned(1),may_alias));
	typedef float v8f  __attribute__((vector_size(32),aligned(1),may_alias));	/* ; lint-ok */
EndHeaderSection

Enumeration : #P : #N : #B : #R : #Q : #K : EndEnumeration   ; piece types; piece = colour*6 + type
#EMPTY		= 12
#STARTFEN	= "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1"

; move = from | to<<6 | flag<<12

#F_DOUBLE	= 1
#F_OO		= 2
#F_OOO		= 3
#F_CAP		= 4
#F_EP		= 5
#F_PROMO	= 8   ; promo: 8..11 = N,B,R,Q ; +4 = capture

#FILE_A	= $0101010101010101
#FILE_H	= $8080808080808080
#RANK_1	= $FF
#RANK_3	= $FF0000
#RANK_6	= $FF0000000000
#RANK_8	= $FF00000000000000

Structure TablesT
	knight.q[64]
	king.q[64]
	pawn.q[128]
	rmask.q[64]
	bmask.q[64]
	roff.l[64]
	boff.l[64]
	between.q[4096]
	line.q[4096]
	zob.q[768]
	zcastle.q[16]
	zep.q[64]
	zstm.q
	slid.q[107648]
	castleMask.a[64]	; rights that survive a move touching this square
	crook.a[4]			; rook start square for K,Q,k,q
	cempty.q[4]			; squares that must be empty
	cking.q[4]			; squares that must not be attacked
EndStructure

Structure PosT
	t.q[6]
	c.q[2]
	key.q
	pawnKey.q
	npKey.q[2]
	checkers.q
	pinned.q
	threats.q
	b.a[64]
	stm.l
	castle.l
	ep.l	; -1 if none
	fifty.l
	ksq.l[2]
	nadd.l	; dirty pieces for the network: piece*64+square
	nsub.l
	add.l[2]
	sub.l[2]
EndStructure

Structure MoveItem
	m.l
	s.l
EndStructure

Structure MoveArr
	i.MoveItem[0]
EndStructure

Global gstTB.TablesT
Global giChess960.i


Procedure.i iLsb(b.q)
	!return __builtin_ctzll(v_b);
EndProcedure


Procedure.i iPopc(b.q)
	!return __builtin_popcountll(v_b);
EndProcedure


Procedure.q qShr(b.q, n.i)
	!return (quad)(((unsigned long long)v_b) >> v_n);
EndProcedure


Procedure.i iPext(b.q, m.q)
	!return __builtin_ia32_pext_di(v_b, v_m);
EndProcedure


Procedure.i iMulHi(a.q, b.q)
	!return (integer)(((unsigned __int128)(unsigned long long)v_a * (unsigned long long)v_b) >> 64);
EndProcedure


Procedure CopyPos(*d.PosT, *s.PosT)
	!__builtin_memcpy(p_d, p_s, sizeof(*p_d));
EndProcedure


Procedure.i iIMin(a.i, b.i)

	If a < b
		ProcedureReturn a
	EndIf

	ProcedureReturn b
EndProcedure


Procedure.i iIMax(a.i, b.i)

	If a > b
		ProcedureReturn a
	EndIf

	ProcedureReturn b
EndProcedure


Procedure.i iClamp(v.i, iLo.i, iHi.i)

	If v < iLo
		ProcedureReturn iLo
	EndIf

	If v > iHi
		ProcedureReturn iHi
	EndIf

	ProcedureReturn v
EndProcedure


Procedure.q qNextRnd(*s.Quad)
	Protected x.q = *s\q

	x		= x ! (x << 13)
	x		= x ! qShr(x, 7)
	x		= x ! (x << 17)
	*s\q	= x
	ProcedureReturn x * $2545F4914F6CDD1D
EndProcedure


Procedure.q qRookAtt(iSq.i, qOcc.q)
	ProcedureReturn gstTB\slid[gstTB\roff[iSq] + iPext(qOcc, gstTB\rmask[iSq])]
EndProcedure


Procedure.q qBishopAtt(iSq.i, qOcc.q)
	ProcedureReturn gstTB\slid[gstTB\boff[iSq] + iPext(qOcc, gstTB\bmask[iSq])]
EndProcedure


Procedure.q qPieceAtt(iType.i, iSq.i, qOcc.q)      ; not for pawns

	Select iType

		Case #N : ProcedureReturn gstTB\knight[iSq]

		Case #B : ProcedureReturn qBishopAtt(iSq, qOcc)

		Case #R : ProcedureReturn qRookAtt(iSq, qOcc)

		Case #Q : ProcedureReturn qBishopAtt(iSq, qOcc) | qRookAtt(iSq, qOcc)

	EndSelect

	ProcedureReturn gstTB\king[iSq]
EndProcedure


Procedure.q qPawnAtts(qBb.q, iCol.i)

	If iCol = 0
		ProcedureReturn ((qBb & ~#FILE_A) << 7) | ((qBb & ~#FILE_H) << 9)
	EndIf

	ProcedureReturn qShr(qBb & ~#FILE_A, 9) | qShr(qBb & ~#FILE_H, 7)
EndProcedure


Procedure.q qSlowRay(iSq.i, qOcc.q, iDiag.i, iEdges.i)   ; edges=0 leaves out the last square of each ray (mask)
	Protected d, iDf, iDr, f, r, a.q

	For d = 0 To 3

		If iDiag
			iDf	= 1 - ((d & 1) * 2)
			iDr	= 1 - (d & 2)
		Else

			Select d

				Case 0
					iDf	= 1
					iDr	= 0

				Case 1
					iDf	= -1
					iDr	= 0

				Case 2
					iDf	= 0
					iDr	= 1

				Case 3
					iDf	= 0
					iDr	= -1

			EndSelect

		EndIf

		f	= (iSq & 7) + iDf
		r	= (iSq >> 3) + iDr

		While f >= 0 And f < 8 And r >= 0 And r < 8

			If iEdges = 0 And (f + iDf < 0 Or f + iDf > 7 Or r + iDr < 0 Or r + iDr > 7)
				Break
			EndIf

			a = a | (1 << ((r * 8) + f))

			If qOcc & (1 << ((r * 8) + f))
				Break
			EndIf

			f + iDf

			r + iDr
		Wend

	Next

	ProcedureReturn a
EndProcedure


Procedure InitTables()
	Protected s, iS2, i, f, r, iF2, iR2, iOff, qSub.q, m.q, qSeed.q = 1070372631187

	For s = 0 To 63
		f	= s & 7
		r	= s >> 3

		For iS2 = 0 To 63
			iF2	= (iS2 & 7) - f
			iR2	= (iS2 >> 3) - r

			If iF2 < 0
				iF2 = -iF2
			EndIf

			If iR2 < 0
				iR2 = -iR2
			EndIf

			If (iF2 = 1 And iR2 = 2) Or (iF2 = 2 And iR2 = 1)
				gstTB\knight[s] = gstTB\knight[s] | (1 << iS2)
			EndIf

			If s <> iS2 And iF2 <= 1 And iR2 <= 1
				gstTB\king[s] = gstTB\king[s] | (1 << iS2)
			EndIf

		Next

		gstTB\pawn[s]		= qPawnAtts(1 << s,	0)
		gstTB\pawn[64 + s]	= qPawnAtts(1 << s,	1)
	Next

	For i = 0 To 1

		For s = 0 To 63
			m = qSlowRay(s, 0, i, 0)

			If i
				gstTB\bmask[s]	= m
				gstTB\boff[s]	= iOff
			Else
				gstTB\rmask[s]	= m
				gstTB\roff[s]	= iOff
			EndIf

			qSub = 0

			Repeat
				gstTB\slid[iOff + iPext(qSub, m)]	= qSlowRay(s, qSub, i, 1)
				qSub								= (qSub - m) & m
			Until qSub = 0

			iOff + (1 << iPopc(m))
		Next

	Next

	For s = 0 To 63

		For iS2 = 0 To 63

			If s <> iS2

				If qRookAtt(s, 0) & (1 << iS2)
					gstTB\between[(s * 64)	+ iS2]	= qRookAtt(s, 1 << iS2) & qRookAtt(iS2, 1 << s)
					gstTB\line[(s * 64)		+ iS2]	= (qRookAtt(s, 0) & qRookAtt(iS2, 0)) | (1 << s) | (1 << iS2)
				ElseIf qBishopAtt(s, 0) & (1 << iS2)
					gstTB\between[(s * 64)	+ iS2]	= qBishopAtt(s, 1 << iS2) & qBishopAtt(iS2, 1 << s)
					gstTB\line[(s * 64)		+ iS2]	= (qBishopAtt(s, 0) & qBishopAtt(iS2, 0)) | (1 << s) | (1 << iS2)
				EndIf

			EndIf

		Next

	Next

	For i = 0 To 767
		gstTB\zob[i] = qNextRnd(@qSeed)
	Next

	For i = 1 To 15
		gstTB\zcastle[i] = qNextRnd(@qSeed)
	Next

	For i = 0 To 7
		m = qNextRnd(@qSeed)

		For r = 0 To 7
			gstTB\zep[(r * 8) + i] = m
		Next

	Next

	gstTB\zstm = qNextRnd(@qSeed)
EndProcedure


Procedure.q qAttackersTo(*p.PosT, iSq.i, qOcc.q)       ; both colours
	ProcedureReturn (gstTB\pawn[iSq] & *p\t[#P] & *p\c[1]) | (gstTB\pawn[64 + iSq] & *p\t[#P] & *p\c[0]) | (gstTB\knight[iSq] & *p\t[#N]) | (gstTB\king[iSq] & *p\t[#K]) | (qRookAtt(iSq, qOcc) & (*p\t[#R] | *p\t[#Q])) | (qBishopAtt(iSq, qOcc) & (*p\t[#B] | *p\t[#Q]))
EndProcedure


; Works out checkers, pinned pieces and all squares attacked by the opponent
Procedure Finish(*p.PosT)
	Protected iUs	= *p\stm, iThem = iUs ! 1, k = *p\ksq[iUs], qOcc.q = *p\c[0] | *p\c[1], qTh.q = *p\c[iThem], qKb.q = 1 << k
	Protected qO2.q	= qOcc ! qKb, qBb.q, a.q, s, qPin.q

	a	= qPawnAtts(*p\t[#P] & qTh, iThem) | gstTB\king[*p\ksq[iThem]]
	qBb	= *p\t[#N] & qTh

	While qBb
		a = a | gstTB\knight[iLsb(qBb)]

		qBb & (qBb - 1)
	Wend

	qBb = (*p\t[#B] | *p\t[#Q]) & qTh

	While qBb
		a = a | qBishopAtt(iLsb(qBb), qO2)

		qBb & (qBb - 1)
	Wend

	qBb = (*p\t[#R] | *p\t[#Q]) & qTh

	While qBb
		a = a | qRookAtt(iLsb(qBb), qO2)

		qBb & (qBb - 1)
	Wend

	*p\threats = a

	If a & qKb
		*p\checkers	= qAttackersTo(*p, k, qOcc) & qTh
	Else
		*p\checkers	= 0
	EndIf

	qBb = ((qRookAtt(k, qTh) & (*p\t[#R] | *p\t[#Q])) | (qBishopAtt(k, qTh) & (*p\t[#B] | *p\t[#Q]))) & qTh

	While qBb
		s = iLsb(qBb)

		qBb & (qBb - 1)

		a = gstTB\between[(k * 64) + s] & qOcc

		If a And (a & (a - 1)) = 0
			qPin = qPin | a
		EndIf

	Wend

	*p\pinned = qPin
EndProcedure


Procedure TogglePiece(*p.PosT, iPc.i, iSq.i)
	Protected iType = iPc, iCol, z.q = gstTB\zob[(iPc * 64) + iSq], b.q = 1 << iSq

	If iPc >= 6
		iType	= iPc - 6
		iCol	= 1
	EndIf

	*p\t[iType]	= *p\t[iType] ! b
	*p\c[iCol]	= *p\c[iCol] ! b
	*p\key		= *p\key ! z

	If iType = #P
		*p\pawnKey		= *p\pawnKey ! z
	Else
		*p\npKey[iCol]	= *p\npKey[iCol] ! z
	EndIf

EndProcedure


Procedure MakeMove(*s.PosT, *p.PosT, m.i)            ; *p = *s after move m
	Protected iFrom = m & 63, iTo = (m >> 6) & 63, iFl = m >> 12, iUs, iPc, iCap, iCs, iRf, iRt, iNpc, i

	CopyPos(*p, *s)

	iUs		= *p\stm
	iPc		= *p\b[iFrom]
	*p\nadd	= 1
	*p\nsub	= 1
	*p\fifty + 1

	If *p\ep >= 0
		*p\key	= *p\key ! gstTB\zep[*p\ep]
		*p\ep	= -1
	EndIf

	If iFl = #F_OO Or iFl = #F_OOO
		i	= (iUs * 2) + iFl - 2
		iRf	= gstTB\crook[i]
		iRt	= (iUs * 56) + 5 - ((iFl - 2) * 2)

		TogglePiece(*p,	iPc,			iFrom)
		TogglePiece(*p,	(iUs * 6) + #R,	iRf)

		*p\b[iFrom]	= #EMPTY
		*p\b[iRf]	= #EMPTY
		TogglePiece(*p,	iPc,			iTo)
		TogglePiece(*p,	(iUs * 6) + #R,	iRt)
		*p\b[iTo]	= iPc
		*p\b[iRt]	= (iUs * 6) + #R
		*p\ksq[iUs]	= iTo
		*p\sub[0]	= (iPc * 64)				+ iFrom
		*p\add[0]	= (iPc * 64)				+ iTo
		*p\sub[1]	= (((iUs * 6) + #R) * 64)	+ iRf
		*p\add[1]	= (((iUs * 6) + #R) * 64)	+ iRt
		*p\nadd		= 2
		*p\nsub		= 2
	Else

		If iFl & #F_CAP
			iCs = iTo

			If iFl = #F_EP
				iCs = iTo ! 8
			EndIf

			iCap = *p\b[iCs]
			TogglePiece(*p, iCap, iCs)

			*p\b[iCs]	= #EMPTY
			*p\sub[1]	= (iCap * 64) + iCs
			*p\nsub		= 2
			*p\fifty	= 0
		EndIf

		iNpc = iPc

		If iFl & #F_PROMO
			iNpc = (iUs * 6) + 1 + (iFl & 3)
		EndIf

		TogglePiece(*p,	iPc,	iFrom)
		TogglePiece(*p,	iNpc,	iTo)

		*p\b[iFrom]	= #EMPTY
		*p\b[iTo]	= iNpc
		*p\sub[0]	= (iPc * 64)	+ iFrom
		*p\add[0]	= (iNpc * 64)	+ iTo

		If iPc = iUs * 6
			*p\fifty = 0

			If iFl = #F_DOUBLE
				i	= iFrom ! 24                                ; square behind the pawn (rank 2->3, 7->6)
				i	= (iFrom + iTo) >> 1

				If gstTB\pawn[(iUs * 64) + i] & *p\t[#P] & *p\c[iUs ! 1]
					*p\ep	= i
					*p\key	= *p\key ! gstTB\zep[i]
				EndIf

			EndIf

		ElseIf iPc = (iUs * 6) + #K
			*p\ksq[iUs] = iTo
		EndIf

	EndIf

	If *p\castle
		*p\key		= *p\key ! gstTB\zcastle[*p\castle]
		*p\castle	= *p\castle & gstTB\castleMask[iFrom] & gstTB\castleMask[iTo]
		*p\key		= *p\key ! gstTB\zcastle[*p\castle]
	EndIf

	*p\stm	= iUs ! 1
	*p\key	= *p\key ! gstTB\zstm
	Finish(*p)
EndProcedure


Procedure MakeNull(*s.PosT, *p.PosT)
	CopyPos(*p, *s)

	If *p\ep >= 0
		*p\key	= *p\key ! gstTB\zep[*p\ep]
		*p\ep	= -1
	EndIf

	*p\nadd	= 0
	*p\nsub	= 0
	*p\fifty + 1
	*p\stm	= *p\stm ! 1
	*p\key	= *p\key ! gstTB\zstm
	Finish(*p)
EndProcedure


Procedure.i iEpLegal(*p.PosT, iFrom.i)
	Protected iUs		= *p\stm, k = *p\ksq[iUs], iCs = *p\ep ! 8, qTh.q
	Protected qOcc.q	= ((*p\c[0] | *p\c[1]) ! (1 << iFrom) ! (1 << iCs)) | (1 << *p\ep)

	qTh = *p\c[iUs ! 1] ! (1 << iCs)
	ProcedureReturn Bool((qAttackersTo(*p, k, qOcc) & qTh & ~(1 << iCs)) = 0)
EndProcedure


Procedure.i iCastleOk(*p.PosT, i.i)                   ; i = 0..3 for K,Q,k,q

	If (*p\castle & (1 << i)) = 0 Or *p\checkers
		ProcedureReturn 0
	EndIf

	If (*p\c[0] | *p\c[1]) & gstTB\cempty[i]
		ProcedureReturn 0
	EndIf

	If *p\threats & gstTB\cking[i]
		ProcedureReturn 0
	EndIf

	If giChess960 And *p\pinned & (1 << gstTB\crook[i])
		ProcedureReturn 0
	EndIf

	ProcedureReturn 1
EndProcedure


Macro AddM(_from, _to, _fl)
	*l\i[n]\m = (_from) | ((_to) << 6) | ((_fl) << 12) : n + 1
EndMacro

Macro AddPromos(_from, _to, _c)
	AddM(_from, _to, 11 + _c) : AddM(_from, _to, 8 + _c) : AddM(_from, _to, 10 + _c) : AddM(_from, _to, 9 + _c)
EndMacro

#GEN_NOISY	= 1
#GEN_QUIET	= 2
#GEN_ALL	= 3


; Generates strictly legal moves, returns the new count
Procedure.i iGenMoves(*p.PosT, *l.MoveArr, n.i, iMode.i)
	Protected iUs		= *p\stm, iThem = iUs ! 1, k = *p\ksq[iUs], qOwn.q = *p\c[iUs], qOpp.q = *p\c[iThem], qOcc.q = qOwn | qOpp
	Protected qChk.q	= -1, qTgt.q, qBb.q, a.q, s, t, x.q, iUp, qPawns.q, qFree.q, qPinned.q = *p\pinned, qPrank.q, iType

	; king

	a = gstTB\king[k] & ~qOwn & ~*p\threats

	If iMode & #GEN_NOISY
		qBb = a & qOpp

		While qBb
			t = iLsb(qBb)

			qBb & (qBb - 1)

			AddM(k, t, #F_CAP)
		Wend

	EndIf

	If iMode & #GEN_QUIET
		qBb = a & ~qOpp

		While qBb
			t = iLsb(qBb)

			qBb & (qBb - 1)

			AddM(k, t, 0)
		Wend

		If *p\castle And *p\checkers = 0

			If iCastleOk(*p, iUs * 2)
				AddM(k, (iUs * 56) + 6, #F_OO)
			EndIf

			If iCastleOk(*p, (iUs * 2) + 1)
				AddM(k, (iUs * 56) + 2, #F_OOO)
			EndIf

		EndIf

	EndIf

	If *p\checkers

		If *p\checkers & (*p\checkers - 1)
			ProcedureReturn n
		EndIf

		qChk = *p\checkers | gstTB\between[(k * 64) + iLsb(*p\checkers)]
	EndIf

	qTgt = 0

	If iMode & #GEN_NOISY
		qTgt = qOpp
	EndIf

	If iMode & #GEN_QUIET
		qTgt = qTgt | ~qOcc
	EndIf

	qTgt = qTgt & qChk

	; pieces
	For iType = #N To #Q
		qBb = *p\t[iType] & qOwn

		If iType = #N
			qBb = qBb & ~qPinned
		EndIf

		While qBb
			s = iLsb(qBb)

			qBb & (qBb - 1)

			a = qPieceAtt(iType, s, qOcc) & qTgt

			If qPinned & (1 << s)
				a = a & gstTB\line[(k * 64) + s]
			EndIf

			While a
				t = iLsb(a)

				a & (a - 1)

				If qOpp & (1 << t)
					AddM(s, t, #F_CAP)
				Else
					AddM(s, t, 0)
				EndIf

			Wend

		Wend

	Next

	; pawns

	qPawns	= *p\t[#P] & qOwn
	iUp		= 8 - (iUs * 16)
	qPrank	= #RANK_8

	If iUs
		qPrank = #RANK_1
	EndIf

	If iMode & #GEN_NOISY
		qBb = qPawns

		While qBb
			s = iLsb(qBb)

			qBb & (qBb - 1)

			a = gstTB\pawn[(iUs * 64) + s] & qOpp & qChk

			If qPinned & (1 << s)
				a = a & gstTB\line[(k * 64) + s]
			EndIf

			While a
				t = iLsb(a)

				a & (a - 1)

				If qPrank & (1 << t)
					AddPromos(s, t, 4)
				Else
					AddM(s, t, #F_CAP)
				EndIf

			Wend

		Wend

		If *p\ep >= 0
			qBb = gstTB\pawn[(iThem * 64) + *p\ep] & qPawns

			While qBb
				s = iLsb(qBb)

				qBb & (qBb - 1)

				If iEpLegal(*p, s)
					AddM(s, *p\ep, #F_EP)
				EndIf

			Wend

		EndIf

	EndIf

	qFree = ~qOcc

	If iUs = 0
		x	= (qPawns << 8) & qFree
	Else
		x	= qShr(qPawns, 8) & qFree
	EndIf

	If iMode & #GEN_NOISY
		a = x & qPrank & qChk

		While a
			t = iLsb(a)

			a & (a - 1)

			s = t - iUp

			If (qPinned & (1 << s)) = 0 Or gstTB\line[(k * 64) + s] & (1 << t)
				AddPromos(s, t, 0)
			EndIf

		Wend

	EndIf

	If iMode & #GEN_QUIET
		a = x & ~qPrank & qChk

		While a
			t = iLsb(a)

			a & (a - 1)

			s = t - iUp

			If (qPinned & (1 << s)) = 0 Or gstTB\line[(k * 64) + s] & (1 << t)
				AddM(s, t, 0)
			EndIf

		Wend

		If iUs = 0
			a	= ((x & #RANK_3) << 8) & qFree & qChk
		Else
			a	= qShr(x & #RANK_6, 8) & qFree & qChk
		EndIf

		While a
			t = iLsb(a)

			a & (a - 1)

			s = t - (2 * iUp)

			If (qPinned & (1 << s)) = 0 Or gstTB\line[(k * 64) + s] & (1 << t)
				AddM(s, t, #F_DOUBLE)
			EndIf

		Wend

	EndIf

	ProcedureReturn n
EndProcedure


; Full legality test for a move that may come from another position (hash move, killer)
Procedure.i iIsLegal(*p.PosT, m.i)
	Protected iFrom = m & 63, iTo = (m >> 6) & 63, iFl = m >> 12, iUs = *p\stm, iPc = *p\b[iFrom], iType, qOcc.q, qTbit.q = 1 << iTo, k = *p\ksq[iUs], iUp

	If m = 0 Or iFl = 6 Or iFl = 7 Or iPc = #EMPTY Or (*p\c[iUs] & (1 << iFrom)) = 0
		ProcedureReturn 0
	EndIf

	iType = iPc - (iUs * 6)

	If iFl = #F_OO Or iFl = #F_OOO

		If iType <> #K Or iTo <> (iUs * 56) + 6 - ((iFl - 2) * 4)
			ProcedureReturn 0
		EndIf

		ProcedureReturn iCastleOk(*p, (iUs * 2) + iFl - 2)
	EndIf

	qOcc = *p\c[0] | *p\c[1]

	If iFl = #F_EP

		If iType <> #P Or *p\ep <> iTo Or (gstTB\pawn[(iUs * 64) + iFrom] & qTbit) = 0
			ProcedureReturn 0
		EndIf

		ProcedureReturn iEpLegal(*p, iFrom)
	EndIf

	If iFl & #F_CAP

		If (*p\c[iUs ! 1] & qTbit) = 0
			ProcedureReturn 0
		EndIf

	Else

		If qOcc & qTbit
			ProcedureReturn 0
		EndIf

	EndIf

	If iType = #P

		If Bool(iFl & #F_PROMO) <> Bool(qTbit & (#RANK_1 | #RANK_8))
			ProcedureReturn 0
		EndIf

		iUp = 8 - (iUs * 16)

		If iFl & #F_CAP

			If (gstTB\pawn[(iUs * 64) + iFrom] & qTbit) = 0
				ProcedureReturn 0
			EndIf

		ElseIf iFl = #F_DOUBLE

			If iTo <> iFrom + (2 * iUp) Or qOcc & (1 << (iFrom + iUp)) Or (iFrom >> 3) <> 1 + (iUs * 5)
				ProcedureReturn 0
			EndIf

		Else

			If iTo <> iFrom + iUp
				ProcedureReturn 0
			EndIf

		EndIf

	Else

		If iFl <> 0 And iFl <> #F_CAP
			ProcedureReturn 0
		EndIf

		If (qPieceAtt(iType, iFrom, qOcc) & qTbit) = 0
			ProcedureReturn 0
		EndIf

		If iType = #K
			ProcedureReturn Bool((*p\threats & qTbit) = 0)
		EndIf

	EndIf

	If *p\checkers

		If *p\checkers & (*p\checkers - 1)
			ProcedureReturn 0
		EndIf

		If ((*p\checkers | gstTB\between[(k * 64) + iLsb(*p\checkers)]) & qTbit) = 0
			ProcedureReturn 0
		EndIf

	EndIf

	If *p\pinned & (1 << iFrom) And (gstTB\line[(k * 64) + iFrom] & qTbit) = 0
		ProcedureReturn 0
	EndIf

	ProcedureReturn 1
EndProcedure


Procedure.i iInsufficientMaterial(*p.PosT)

	If *p\t[#P] | *p\t[#R] | *p\t[#Q]
		ProcedureReturn 0
	EndIf

	ProcedureReturn Bool(iPopc(*p\t[#N] | *p\t[#B]) <= 1)
EndProcedure


; ---------------------------------------------------------------- text I/O
Procedure.s sSqName(s.i)
	ProcedureReturn Chr(97 + (s & 7)) + Chr(49 + (s >> 3))
EndProcedure


Procedure.s sMoveStr(*p.PosT, m.i)
	Protected iFl = m >> 12, t = (m >> 6) & 63, r.s

	If m = 0
		ProcedureReturn "0000"
	EndIf

	If giChess960 And (iFl = #F_OO Or iFl = #F_OOO)
		t = gstTB\crook[((t >> 5) & 2) + iFl - 2]
	EndIf

	r = sSqName(m & 63) + sSqName(t)

	If iFl & #F_PROMO
		r + Mid("nbrq", (iFl & 3) + 1, 1)
	EndIf

	ProcedureReturn r
EndProcedure


; memory that has to be there: a new block, or *Old made bigger; without it the program stops with a message
Procedure.i iNeedMem(iSize.i, *pOld.Integer = 0)
	Protected *pNew.Integer

	If *pOld
		*pNew	= ReAllocateMemory(*pOld, iSize)
	Else
		*pNew	= AllocateMemory(iSize)
	EndIf

	If *pNew = 0
		PrintN("info string out of memory (" + Str(iSize) + " bytes)")
		End 1
	EndIf

	ProcedureReturn *pNew
EndProcedure


Procedure.i iParseMove(*p.PosT, s.s)
	Protected *l.MoveArr = iNeedMem(256 * SizeOf(MoveItem)), n, i, r, t

	n	= iGenMoves(*p, *l, 0, #GEN_ALL)
	s	= LCase(s)

	For i = 0 To n - 1

		If sMoveStr(*p, *l\i[i]\m) = s
			r = *l\i[i]\m
			Break
		EndIf

	Next

	If r = 0                                           ; accept both castling notations

		For i = 0 To n - 1
			t = *l\i[i]\m >> 12

			If t = #F_OO Or t = #F_OOO

				If s = sSqName(*l\i[i]\m & 63) + sSqName((*l\i[i]\m >> 6) & 63) Or s = sSqName(*l\i[i]\m & 63) + sSqName(gstTB\crook[(*p\stm * 2) + t - 2])
					r = *l\i[i]\m
					Break
				EndIf

			EndIf

		Next

	EndIf

	FreeMemory(*l)
	ProcedureReturn r
EndProcedure


Procedure.q qRangeMask(a.i, b.i)
	Protected i, m.q

	If a > b
		Swap a, b
	EndIf

	For i = a To b
		m = m | (1 << i)
	Next

	ProcedureReturn m
EndProcedure


Structure CastleT
	mask.a[64]
	rook.a[4]
	emp.q[4]
	kin.q[4]
EndStructure


Procedure.i iSetFen(*p.PosT, sFen.s)                   ; returns 0 when the position is unusable
	Protected i, f, r = 7, sCh.s, iPc, s.s, iCol, iSide, iRs, iKt, iRt, n, iKs, iRights, stCt.CastleT

	sFen = Trim(ReplaceString(sFen, "  ", " "))

	FillMemory(*p, SizeOf(PosT))

	For i = 0 To 63
		*p\b[i] = #EMPTY
	Next

	s = StringField(sFen, 1, " ")

	For i = 1 To Len(s)
		sCh = Mid(s, i, 1)

		Select sCh

			Case "/"
				r - 1

				f = 0

			Case "1", "2", "3", "4", "5", "6", "7", "8" : f + Val(sCh)

			Default
				iPc = FindString("PNBRQKpnbrqk", sCh) - 1

				If iPc < 0 Or f > 7 Or r < 0
					ProcedureReturn 0
				EndIf

				*p\b[(r * 8) + f] = iPc
				TogglePiece(*p, iPc, (r * 8) + f)

				f + 1

		EndSelect

	Next

	If iPopc(*p\t[#K] & *p\c[0]) <> 1 Or iPopc(*p\t[#K] & *p\c[1]) <> 1 Or *p\t[#P] & (#RANK_1 | #RANK_8)
		ProcedureReturn 0
	EndIf

	If iPopc(*p\c[0]) > 16 Or iPopc(*p\c[1]) > 16
		ProcedureReturn 0
	EndIf

	*p\ksq[0]	= iLsb(*p\t[#K] & *p\c[0])
	*p\ksq[1]	= iLsb(*p\t[#K] & *p\c[1])

	If StringField(sFen, 2, " ") = "b"
		*p\stm	= 1
		*p\key	= *p\key ! gstTB\zstm
	EndIf

	; castling (KQkq, or rook files for Chess960)
	; built locally and only written when different: other threads may be playing games with the same tables
	For i = 0 To 63
		stCt\mask[i] = 15
	Next

	s = StringField(sFen, 3, " ")

	For i = 1 To Len(s)
		sCh = Mid(s, i, 1)

		If sCh = "-"
			Break
		EndIf

		iCol	= Bool(LCase(sCh) = sCh)
		iKs		= *p\ksq[iCol]
		sCh		= UCase(sCh)
		iRs		= -1

		If iKs >> 3 <> iCol * 7
			Continue
		EndIf

		Select sCh

			Case "K"

				For n = iKs + 1 To (iCol * 56) + 7

					If *p\b[n] = (iCol * 6) + #R
						iRs = n
					EndIf

				Next

			Case "Q"

				For n = iKs - 1 To iCol * 56 Step -1

					If *p\b[n] = (iCol * 6) + #R
						iRs = n
					EndIf

				Next

			Case "A", "B", "C", "D", "E", "F", "G", "H" : iRs = (iCol * 56) + Asc(sCh) - 65

		EndSelect

		If iRs < 0
			Continue
		EndIf

		If *p\b[iRs] <> (iCol * 6) + #R
			Continue
		EndIf

		iSide			= Bool(iRs < iKs)
		n				= (iCol * 2) + iSide
		iKt				= (iCol * 56) + 6 - (iSide * 4)
		iRt				= (iCol * 56) + 5 - (iSide * 2)
		stCt\rook[n]	= iRs
		stCt\mask[iRs]	= stCt\mask[iRs] & ~(1 << n)
		stCt\mask[iKs]	= stCt\mask[iKs] & ~(3 << (iCol * 2))
		stCt\kin[n]		= qRangeMask(iKs, iKt)
		stCt\emp[n]		= (qRangeMask(iKs, iKt) | qRangeMask(iRs, iRt)) & ~(1 << iKs) & ~(1 << iRs)
		iRights			= iRights | (1 << n)
	Next

	If iRights

		For i = 0 To 63

			If gstTB\castleMask[i] <> stCt\mask[i]
				gstTB\castleMask[i] = stCt\mask[i]
			EndIf

		Next

		For i = 0 To 3

			If gstTB\crook[i] <> stCt\rook[i]
				gstTB\crook[i] = stCt\rook[i]
			EndIf

			If gstTB\cempty[i] <> stCt\emp[i]
				gstTB\cempty[i] = stCt\emp[i]
			EndIf

			If gstTB\cking[i] <> stCt\kin[i]
				gstTB\cking[i] = stCt\kin[i]
			EndIf

		Next

	EndIf

	*p\castle	= iRights
	*p\key		= *p\key ! gstTB\zcastle[iRights]
	*p\ep		= -1
	s			= StringField(sFen, 4, " ")

	If Len(s) = 2
		i = Asc(Left(s, 1)) - 97 + ((Asc(Mid(s, 2, 1)) - 49) * 8)

		If i >= 0 And i < 64

			If i >> 3 = 5 - (*p\stm * 3) And *p\b[i ! 8] = (*p\stm ! 1) * 6 And *p\b[i] = #EMPTY And gstTB\pawn[((*p\stm ! 1) * 64) + i] & *p\t[#P] & *p\c[*p\stm]
				*p\ep	= i
				*p\key	= *p\key ! gstTB\zep[i]
			EndIf

		EndIf

	EndIf

	*p\fifty = Val(StringField(sFen, 5, " "))
	Finish(*p)

	If qAttackersTo(*p, *p\ksq[*p\stm ! 1], *p\c[0] | *p\c[1]) & *p\c[*p\stm]
		ProcedureReturn 0
	EndIf

	ProcedureReturn 1
EndProcedure


Procedure.s sGetFen(*p.PosT)
	Protected r, f, e, s.s, iPc

	For r = 7 To 0 Step -1
		e = 0

		For f = 0 To 7
			iPc = *p\b[(r * 8) + f]

			If iPc = #EMPTY
				e + 1
			Else

				If e
					s + Str(e)

					e = 0
				EndIf

				s + Mid("PNBRQKpnbrqk", iPc + 1, 1)
			EndIf

		Next

		If e
			s + Str(e)
		EndIf

		If r
			s + "/"
		EndIf

	Next

	s + " " + Mid("wb", *p\stm + 1, 1) + " "

	If *p\castle = 0
		s + "-"
	EndIf

	For r = 0 To 3

		If *p\castle & (1 << r)
			s + Mid("KQkq", r + 1, 1)
		EndIf

	Next

	If *p\ep >= 0
		s + " " + sSqName(*p\ep)
	Else
		s + " -"
	EndIf

	ProcedureReturn s + " " + Str(*p\fifty) + " 1"
EndProcedure


Structure PerftStack
	p.PosT[16]
	l.MoveItem[4096]
EndStructure


Procedure.q qPerft(*s.PerftStack, d.i, iPly.i)
	Protected n, i, r.q, *l.MoveArr = @*s\l[iPly * 256]

	n = iGenMoves(@*s\p[iPly], *l, 0, #GEN_ALL)

	If d <= 1
		ProcedureReturn n
	EndIf

	For i = 0 To n - 1
		MakeMove(@*s\p[iPly], @*s\p[iPly + 1], *l\i[i]\m)

		r + qPerft(*s, d - 1, iPly + 1)
	Next

	ProcedureReturn r
EndProcedure


Procedure KeepAwake()                                ; no standby while this program runs
	Protected l = OpenLibrary(#PB_Any, "kernel32.dll")

	If l
		CallFunction(l, "SetThreadExecutionState", $80000001)
	EndIf

EndProcedure


; IDE Options = PureBasic 6.50 (Windows - x64)
; ExecutableFormat = Console
; CursorPosition = 18
; FirstLine = 2
; Folding = -------
; Optimizer
; EnableXP
; DPIAware
; Compiler = PureBasic 6.50 - C Backend (Windows - x64)
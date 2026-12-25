; ============================================================================
;  search.pbi - transposition table, move ordering, alpha-beta search, SMP
; ============================================================================

#MATE	= 32000
#MATEIN	= 31000	; scores beyond this are mates
#INF	= 32100
#NONE	= 32101
#SSO	= 8		; stack offset so ply-6 is always valid

#B_UPPER	= 1
#B_LOWER	= 2
#B_EXACT	= 3

Structure TTParts
	move.u
	score.w
	eval.w
	depth.b
	flags.a                                            ; bound | pv<<2 | generation<<3
EndStructure

Structure TTData
	StructureUnion
		d.q
		p.TTParts
	EndStructureUnion
EndStructure

Structure TTEntry
	key.q
	dat.q
EndStructure

Structure TTCluster
	e.TTEntry[4]
EndStructure

Structure Shorts
	w.w[0]
EndStructure

Structure StackT
	move.l
	ev.l
	excl.l
	stage.l
	ttm.l
	n.l
	cur.l
	nbad.l
	killer.l
	thr.l
	cutoffs.l
	dext.l
	*ch.Shorts                                         ; continuation history slice of the move made here
	l.MoveItem[256]
	bad.l[64]
	tq.l[64]
	tc.l[32]
EndStructure

Structure RootMove
	m.l
	score.l
	prev.l
	sel.l
	nodes.q
	pvn.l
	pv.l[#MAXPLY + 1]
EndStructure

#CHSIZE = 768 * 769

Structure ThreadT
	acc.w[(#MAXPLY + 8) * 2 * #H]
	ok.a[(#MAXPLY + 8) * 2]
	pos.PosT[#MAXPLY + 8]
	ss.StackT[#MAXPLY + 24]
	hist.w[8 * 4096]
	cap.w[768 * 8]
	cont.w[#CHSIZE]
	pcorr.w[2 * 16384]
	ncorr.w[4 * 16384]
	ccorr.w[768 * 12 * 64]
	keys.q[2048 + #MAXPLY]
	base.l                                             ; index of the root key in keys
	id.l
	sel.l
	rootDepth.l
	nmpMin.l
	pvIdx.l
	nrm.l
	silent.l
	nodes.q
	nodeLimit.q
	softNodes.q
	doneDepth.l
	bestScore.l
	*tt
	ttn.q
	pvn.l[#MAXPLY + 8]
	pv.l[(#MAXPLY + 8) * (#MAXPLY + 8)]
	rm.RootMove[256]
EndStructure

Structure LimitsT
	depth.i
	nodes.q
	movetime.q
	mate.i
	infinite.i
	timed.i
	t.q[2]
	inc.q[2]
	mtg.i
EndStructure

Global *gpTT.Integer, giTTMem, gqTTN.q, giTTGen.i
Global giStopFlag.i, giPondering.i, gqStartT.q, gqSoftT.q, gqHardT.q, gstLim.LimitsT, gqQpcF.q
Global giOptThreads.i	= 1, giOptMultiPV.i = 1, giOptOverhead.i = 20, giOptWDL.i = 0, giOptElo.i = 0
Global Dim garr_Lmr.l(64 * 64)
Global Dim garr_Th.i(255)
Global Dim garr_ThH.i(255)
Global giOutMutex.i		= CreateMutex()

QueryPerformanceFrequency_(@gqQpcF)


Procedure.q qNowMs()
	Protected c.q

	QueryPerformanceCounter_(@c)
	ProcedureReturn c * 1000 / gqQpcF
EndProcedure


Procedure Out(s.s)
	LockMutex(giOutMutex)

	PrintN(s)

	UnlockMutex(giOutMutex)
EndProcedure


Procedure InitSearch()
	Protected d, m

	For d = 1 To 63

		For m = 1 To 63
			garr_Lmr((d * 64) + m) = Int(1024 * (0.75 + (Log(d) * Log(m) / 1.95)))
		Next

	Next

EndProcedure


Procedure.i iAllocTT(iMb.i)
	Protected n.q = iMb * 16384                         ; clusters of 64 bytes

	If giTTMem
		FreeMemory(giTTMem)

		giTTMem = 0
	EndIf

	giTTMem = AllocateMemory((n * 64) + 64)

	While giTTMem = 0 And n > 16384
		n		= n / 2
		giTTMem	= AllocateMemory((n * 64) + 64)
	Wend

	If giTTMem = 0
		PrintN("info string out of memory for the hash table")
		End 1
	EndIf

	*gpTT	= (giTTMem + 63) & ~63
	gqTTN	= n
	ProcedureReturn n / 16384
EndProcedure


Procedure Prefetch(*t.ThreadT, qKey.q)
	Protected *a.Integer = *t\tt + (iMulHi(qKey, *t\ttn) * 64)
	!__builtin_prefetch(p_a);
EndProcedure


Procedure.i iTTProbe(*t.ThreadT, qKey.q, *d.TTData)
	Protected *c.TTCluster = *t\tt + (iMulHi(qKey, *t\ttn) * 64), i, d.q

	For i = 0 To 3
		d = *c\e[i]\dat

		If (*c\e[i]\key ! d) = qKey And d
			*d\d = d
			ProcedureReturn 1
		EndIf

	Next

	*d\d = 0
	ProcedureReturn 0
EndProcedure


Procedure TTStore(*t.ThreadT, qKey.q, iMove.i, iScore.i, iEv.i, iDepth.i, iBound.i, iPv.i, iPly.i)
	Protected *c.TTCluster = *t\tt + (iMulHi(qKey, *t\ttn) * 64), i, d.TTData, o.TTData, *b.TTEntry, iWorst = 99999, v

	If iScore >= #MATEIN And iScore < #INF
		iScore + iPly
	ElseIf iScore <= -#MATEIN And iScore > -#INF
		iScore - iPly
	EndIf

	For i = 0 To 3
		o\d = *c\e[i]\dat

		If o\d = 0 Or (*c\e[i]\key ! o\d) = qKey
			*b = @*c\e[i]

			If o\d And iBound <> #B_EXACT And o\p\flags >> 3 = giTTGen And iDepth + 4 + (iPv * 2) <= o\p\depth
				ProcedureReturn
			EndIf

			If iMove = 0 And o\d
				iMove = o\p\move
			EndIf

			Break
		EndIf

		v = o\p\depth - (((giTTGen - (o\p\flags >> 3)) & 31) * 8)

		If v < iWorst
			iWorst	= v
			*b		= @*c\e[i]
		EndIf

	Next

	d\p\move	= iMove
	d\p\score	= iScore
	d\p\eval	= iEv
	d\p\depth	= iDepth
	d\p\flags	= iBound | (iPv << 2) | (giTTGen << 3)
	*b\dat		= d\d
	*b\key		= qKey ! d\d
EndProcedure


; --------------------------------------------------------------- evaluation
Procedure.i iPMirror(*p.PosT, iPersp.i)

	If *p\ksq[iPersp] & 4
		ProcedureReturn 7
	EndIf

	ProcedureReturn 0
EndProcedure


Procedure AccRefresh(*t.ThreadT, iPly.i, iPersp.i)
	Protected *p.PosT = @*t\pos[iPly], *a.Integer = @*t\acc[((iPly * 2) + iPersp) * #H], qBb.q = *p\c[0] | *p\c[1], s, iMir = iPMirror(*p, iPersp)

	VecCopy(*a, @*gpNet\ftb[0])

	While qBb
		s = iLsb(qBb)

		qBb & (qBb - 1)

		VecAdd(*a, @*gpNet\ftw[iFeatIdx(iPersp, (*p\b[s] * 64) + s, iMir) * #H])
	Wend

	*t\ok[(iPly * 2) + iPersp] = 1
EndProcedure


Procedure AccStep(*t.ThreadT, iPly.i, iPersp.i)        ; ply from ply-1
	Protected *p.PosT = @*t\pos[iPly], *d.Integer = @*t\acc[((iPly * 2) + iPersp) * #H], *s.Integer = @*t\acc[(((iPly - 1) * 2) + iPersp) * #H], iMir = iPMirror(*p, iPersp)

	If *p\nadd = 0
		VecCopy(*d, *s)
	Else
		Protected *a.Integer = @*gpNet\ftw[iFeatIdx(iPersp, *p\add[0], iMir) * #H], *b.Integer = @*gpNet\ftw[iFeatIdx(iPersp, *p\sub[0], iMir) * #H]

		If *p\nsub = 1
			VecCopyAdd(*d, *s, *a, *b)
		ElseIf *p\nadd = 1
			VecCopyAddSub2(*d, *s, *a, *b, @*gpNet\ftw[iFeatIdx(iPersp, *p\sub[1], iMir) * #H])
		Else
			VecCopyAdd(*d,	*s,	*a,														*b)
			VecCopyAdd(*d,	*d,	@*gpNet\ftw[iFeatIdx(iPersp, *p\add[1], iMir) * #H],	@*gpNet\ftw[iFeatIdx(iPersp, *p\sub[1], iMir) * #H])
		EndIf

	EndIf

	*t\ok[(iPly * 2) + iPersp] = 1
EndProcedure


Procedure.i iNnEval(*t.ThreadT, iPly.i)
	Protected c, q, *p.PosT = @*t\pos[iPly], b, v.q

	For c = 0 To 1
		q = iPly

		While *t\ok[(q * 2) + c] = 0

			If q = 0
				q = -1
				Break
			EndIf

			If (*t\pos[q]\ksq[c] ! *t\pos[q - 1]\ksq[c]) & 4
				q = -1
				Break
			EndIf

			q - 1
		Wend

		If q < 0
			AccRefresh(*t, iPly, c)
		Else

			While q < iPly
				q + 1
				AccStep(*t, q, c)
			Wend

		EndIf

	Next

	b	= (iPopc(*p\c[0] | *p\c[1]) - 1) / 4
	c	= *p\stm
	v	= iVecOut(@*t\acc[((iPly * 2)	+ c) * #H], @*t\acc[((iPly * 2)	+ (c ! 1)) * #H], @*gpNet\outw[b * 2 * #H])
	v	= (v / #QA)						+ *gpNet\outb[b]
	ProcedureReturn v * #SCALE / (#QA * #QB)
EndProcedure


; one side has only its king: know the stalemates and dead draws, and how to drive the king to a corner

#LIGHTSQ = $55AA55AA55AA55AA


Procedure.i iBareKing(*p.PosT, v.i)

	Structure SmallList
		b.a[2048]
	EndStructure

	Protected l.SmallList, s = Bool(iPopc(*p\c[0]) = 1), iWk = *p\ksq[1 - s], iSk = *p\ksq[s], f = iWk & 7, r = iWk >> 3, iNear, qLt.q = #LIGHTSQ, qLb.q, qDb.q, x

	If *p\stm <> s And *p\checkers = 0

		If iGenMoves(*p, @l, 0, #GEN_ALL) = 0
			ProcedureReturn 0
		EndIf

	EndIf

	If *p\t[#P]
		ProcedureReturn v
	EndIf

	x		= iSk & 7
	iNear	= Abs(f - x)
	x		= iSk >> 3
	x		= Abs(r - x)
	iNear	= iIMax(iNear, x)

	If (*p\t[#Q] | *p\t[#R]) = 0
		qLb	= *p\t[#B] & qLt
		qDb	= *p\t[#B] ! qLb

		If *p\t[#N] = 0 And (qLb = 0 Or qDb = 0)
			ProcedureReturn 0
		EndIf

		If iPopc(*p\t[#N]) = 1 And iPopc(*p\t[#B]) = 1

			If *p\t[#B] & qLt
				f = 7 - f
			EndIf

			x = 1500 + (Abs(7 - r - f) * 70) + ((7 - iNear) * 15)    ; bishop + knight: only the bishop's corners will do

			If *p\stm <> s
				x = -x
			EndIf

			ProcedureReturn x
		EndIf

	EndIf

	f	= iIMin(f,	7 - f)
	r	= iIMin(r,	7 - r)
	x	= iIMax(Abs(v), 1500) + 250 - (((f * f) + (r * r)) * 10) + ((7 - iNear) * 15)

	If *p\stm <> s
		x = -x
	EndIf

	ProcedureReturn x
EndProcedure


Procedure.i iEvaluate(*t.ThreadT, iPly.i)
	Protected *p.PosT = @*t\pos[iPly], v, m

	If (*p\t[#P] | *p\t[#B] | *p\t[#R] | *p\t[#Q]) = 0 And iPopc(*p\t[#N]) <= 2
		ProcedureReturn 0
	EndIf   ; knights alone cannot force mate

	If giNetOK
		v	= iNnEval(*t, iPly)
	Else
		v	= iHceEval(*p)
	EndIf

	If *t\silent <> 2                                  ; 2 = raw scores for training data
		m	= (iPopc(*p\t[#P]) * 1) + ((iPopc(*p\t[#N]) + iPopc(*p\t[#B])) * 3) + (iPopc(*p\t[#R]) * 5) + (iPopc(*p\t[#Q]) * 9)
		v	= v * (220 + m) / 280
	EndIf

	If (*p\c[0] & (*p\c[0] - 1)) = 0 Or (*p\c[1] & (*p\c[1] - 1)) = 0
		ProcedureReturn iBareKing(*p, v)
	EndIf   ; not faded: shuffling would look as good as progress

	v = v * (220 - *p\fifty) / 220
	ProcedureReturn iClamp(v, -29000, 29000)
EndProcedure


; --------------------------------------------------------------- static exchange
Procedure.i iPVal(iType.i)

	Select iType

		Case 0, 6 : ProcedureReturn 100

		Case 1, 7 : ProcedureReturn 320

		Case 2, 8 : ProcedureReturn 330

		Case 3, 9 : ProcedureReturn 500

		Case 4, 10 : ProcedureReturn 950

	EndSelect

	ProcedureReturn 0
EndProcedure


Procedure.i iSee(*p.PosT, m.i, iThr.i)                 ; is the exchange worth at least thr?
	Protected iFrom = m & 63, iTo = (m >> 6) & 63, iFl = m >> 12, v, qOcc.q, qAtt.q, iStm, qSa.q, qBb.q, iType, iRes = 1, qDiag.q, qOrth.q

	If iFl = #F_OO Or iFl = #F_OOO
		ProcedureReturn Bool(iThr <= 0)
	EndIf

	v = -iThr

	If iFl = #F_EP
		v + 100
	Else
		v + iPVal(*p\b[iTo])
	EndIf

	If iFl & #F_PROMO
		v + iPVal((iFl & 3) + 1) - 100
	EndIf

	If v < 0
		ProcedureReturn 0
	EndIf

	If iFl & #F_PROMO
		v	= iPVal((iFl & 3) + 1) - v
	Else
		v	= iPVal(*p\b[iFrom]) - v
	EndIf

	If v <= 0
		ProcedureReturn 1
	EndIf

	qOcc = (*p\c[0] | *p\c[1]) & ~(1 << iFrom) | (1 << iTo)

	If iFl = #F_EP
		qOcc = qOcc ! (1 << (iTo ! 8))
	EndIf

	qDiag	= *p\t[#B] | *p\t[#Q]
	qOrth	= *p\t[#R] | *p\t[#Q]
	qAtt	= qAttackersTo(*p, iTo, qOcc) & qOcc
	iStm	= *p\stm

	Repeat
		iStm	= iStm ! 1
		qAtt	= qAtt & qOcc
		qSa		= qAtt & *p\c[iStm]

		If qSa = 0
			Break
		EndIf

		iRes = iRes ! 1

		For iType = #P To #K
			qBb = qSa & *p\t[iType]

			If qBb
				Break
			EndIf

		Next

		If iType = #K

			If qAtt & *p\c[iStm ! 1]
				iRes = iRes ! 1
			EndIf

			Break
		EndIf

		v = iPVal(iType) - v

		If v < iRes
			Break
		EndIf

		qOcc = qOcc ! (qBb & -qBb)

		If iType = #P Or iType = #B Or iType = #Q
			qAtt = qAtt | (qBishopAtt(iTo, qOcc) & qDiag)
		EndIf

		If iType = #R Or iType = #Q
			qAtt = qAtt | (qRookAtt(iTo, qOcc) & qOrth)
		EndIf

	ForEver

	ProcedureReturn iRes
EndProcedure


; --------------------------------------------------------------- histories and move picking
Procedure HUpd(*w.Word, b.i, iMx.i)
	Protected h = *w\w, iAb = b

	If iAb < 0
		iAb = -iAb
	EndIf

	*w\w = h + b - (h * iAb / iMx)
EndProcedure


Procedure.i iHIdx(*p.PosT, m.i)
	ProcedureReturn (((*p\stm * 4) + ((qShr(*p\threats, m & 63) & 1) * 2) + (qShr(*p\threats, (m >> 6) & 63) & 1)) * 4096) + (m & 4095)
EndProcedure


Procedure.i iCapIdx(*p.PosT, m.i)
	Protected c = *p\b[(m >> 6) & 63]

	If c = #EMPTY
		c = 6

		If m >> 12 = #F_EP
			c = 0
		EndIf

	ElseIf c >= 6
		c - 6
	EndIf

	ProcedureReturn (((*p\b[m & 63] * 64) + ((m >> 6) & 63)) * 8) + c
EndProcedure


Procedure.i iQuietHist(*t.ThreadT, *p.PosT, *pSs.StackT, m.i)
	Protected i = (*p\b[m & 63] * 64) + ((m >> 6) & 63), *pS1.StackT = *pSs - SizeOf(StackT), *pS2.StackT = *pS1 - SizeOf(StackT)
	ProcedureReturn *t\hist[iHIdx(*p, m)] + *pS1\ch\w[i] + *pS2\ch\w[i]
EndProcedure


Procedure UpdCont(*pSs.StackT, i.i, b.i)
	Protected *s.StackT = *pSs - SizeOf(StackT)

	If *s\move
		HUpd(@*s\ch\w[i], b, 16384)
	EndIf

	*s - SizeOf(StackT)

	If *s\move
		HUpd(@*s\ch\w[i], b, 16384)
	EndIf

	*s - (2 * SizeOf(StackT))

	If *s\move
		HUpd(@*s\ch\w[i], b / 2, 16384)
	EndIf

EndProcedure


Procedure UpdQuiet(*t.ThreadT, *p.PosT, *pSs.StackT, m.i, b.i)
	HUpd(@*t\hist[iHIdx(*p, m)], b, 16384)

	UpdCont(*pSs, (*p\b[m & 63] * 64) + ((m >> 6) & 63), b)
EndProcedure


Macro IsNoisy(_m)
	((_m) & $C000)                                     ; capture or promotion
EndMacro

#ST_TT		= 0
#ST_GENC	= 1
#ST_CAP		= 2
#ST_KILL	= 3
#ST_GENQ	= 4
#ST_QUIET	= 5
#ST_BAD		= 6
#ST_END		= 7


Procedure.i iPickBest(*pSs.StackT)
	Protected i, b = *pSs\cur, iBs = *pSs\l[b]\s, m

	For i = b + 1 To *pSs\n - 1

		If *pSs\l[i]\s > iBs
			iBs	= *pSs\l[i]\s
			b	= i
		EndIf

	Next

	m					= *pSs\l[b]\m
	*pSs\l[b]\m			= *pSs\l[*pSs\cur]\m
	*pSs\l[b]\s			= *pSs\l[*pSs\cur]\s
	*pSs\l[*pSs\cur]\m	= m
	*pSs\l[*pSs\cur]\s	= iBs
	*pSs\cur + 1
	ProcedureReturn m
EndProcedure


; qs: 0 = main search, 1 = captures only, 2 = evasions
Procedure.i iNextMove(*t.ThreadT, *p.PosT, *pSs.StackT, iSkipQ.i, iQs.i)
	Protected m, i, c, iPc, s, qThr.q, iUs, iTo

	Repeat

		Select *pSs\stage

			Case #ST_TT
				*pSs\stage = #ST_GENC

				If *pSs\ttm
					ProcedureReturn *pSs\ttm
				EndIf

			Case #ST_GENC
				*pSs\n		= iGenMoves(*p, @*pSs\l[0], 0, #GEN_NOISY)
				*pSs\cur	= 0
				*pSs\nbad	= 0

				For i = 0 To *pSs\n - 1
					m	= *pSs\l[i]\m
					c	= iCapIdx(*p, m)
					s	= *t\cap[c] + (iPVal(*p\b[(m >> 6) & 63]) * 16)

					If m >> 12 = #F_EP
						s + 1600
					EndIf

					If m & $8000

						If (m >> 12) & 3 = 3
							s + 15000
						Else
							s - 30000
						EndIf

					EndIf

					*pSs\l[i]\s = s
				Next

				*pSs\stage = #ST_CAP

			Case #ST_CAP

				If *pSs\cur < *pSs\n
					m = iPickBest(*pSs)

					If m = *pSs\ttm
						Continue
					EndIf

					If iQs
						ProcedureReturn m
					EndIf

					If iSee(*p, m, -*pSs\l[*pSs\cur - 1]\s / 48) = 0

						If *pSs\nbad < 64
							*pSs\bad[*pSs\nbad] = m
							*pSs\nbad + 1
						EndIf

						Continue
					EndIf

					ProcedureReturn m
				EndIf

				If iQs = 1
					ProcedureReturn 0
				EndIf

				*pSs\stage = #ST_KILL

			Case #ST_KILL
				*pSs\stage = #ST_GENQ

				If iSkipQ = 0 And *pSs\killer And *pSs\killer <> *pSs\ttm And iIsLegal(*p, *pSs\killer)
					ProcedureReturn *pSs\killer
				EndIf

			Case #ST_GENQ
				*pSs\stage	= #ST_QUIET
				*pSs\n		= 0
				*pSs\cur	= 0

				If iSkipQ = 0
					*pSs\n					= iGenMoves(*p, @*pSs\l[0], 0, #GEN_QUIET)
					iUs						= *p\stm
					qThr					= qPawnAtts(*p\t[#P] & *p\c[iUs ! 1], iUs ! 1)
					Protected *pS1.StackT	= *pSs - SizeOf(StackT), *pS2.StackT = *pS1 - SizeOf(StackT), *pS4.StackT = *pS2 - (2 * SizeOf(StackT))

					For i = 0 To *pSs\n - 1
						m	= *pSs\l[i]\m
						iTo	= (m >> 6) & 63
						iPc	= *p\b[m & 63]
						c	= (iPc * 64) + iTo
						s	= *t\hist[iHIdx(*p, m)] + *pS1\ch\w[c] + *pS2\ch\w[c] + (*pS4\ch\w[c] / 2)
						iPc	= iPc - (iUs * 6)

						If iPc <> #P And iPc <> #K

							If qThr & (1 << (m & 63))
								s + 6000 + (iPc * 1500)
							EndIf

							If qThr & (1 << iTo)
								s - 6000 - (iPc * 1500)
							EndIf

						EndIf

						*pSs\l[i]\s = s
					Next

				EndIf

			Case #ST_QUIET

				If iSkipQ = 0 And *pSs\cur < *pSs\n
					m = iPickBest(*pSs)

					If m = *pSs\ttm Or (m = *pSs\killer And iQs = 0)
						Continue
					EndIf

					If m = *pSs\killer
						Continue
					EndIf

					ProcedureReturn m
				EndIf

				*pSs\stage	= #ST_BAD
				*pSs\cur	= 0

			Case #ST_BAD

				If *pSs\cur < *pSs\nbad
					*pSs\cur + 1
					ProcedureReturn *pSs\bad[*pSs\cur - 1]
				EndIf

				ProcedureReturn 0

		EndSelect

	ForEver

EndProcedure


; --------------------------------------------------------------- search helpers
Procedure DoMove(*t.ThreadT, *pSs.StackT, iPly.i, m.i)
	Protected *p.PosT = @*t\pos[iPly]

	*pSs\move	= m
	*pSs\ch		= @*t\cont[((*p\b[m & 63] * 64) + ((m >> 6) & 63)) * 768]

	MakeMove(*p, @*t\pos[iPly + 1], m)

	Prefetch(*t, *t\pos[iPly + 1]\key)

	*t\ok[(iPly * 2)	+ 2]			= 0
	*t\ok[(iPly * 2)	+ 3]			= 0
	*t\keys[*t\base		+ iPly	+ 1]	= *t\pos[iPly	+ 1]\key
	*t\nodes + 1
EndProcedure


Procedure.i iIsDraw(*t.ThreadT, iPly.i)
	Protected *p.PosT = @*t\pos[iPly], i, k = *t\base + iPly, iCnt2, iLim

	If *p\fifty >= 100

		If *p\checkers = 0
			ProcedureReturn 1
		EndIf

		ProcedureReturn Bool(iGenMoves(*p, @*t\ss[iPly + #SSO]\l[0], 0, #GEN_ALL) > 0)
	EndIf

	iLim = iIMin(*p\fifty, k)

	For i = 4 To iLim Step 2

		If *t\keys[k - i] = *p\key

			If i < iPly
				ProcedureReturn 1
			EndIf

			iCnt2 + 1

			If iCnt2 = 2
				ProcedureReturn 1
			EndIf

		EndIf

	Next

	ProcedureReturn iInsufficientMaterial(*p)
EndProcedure


Procedure.i iCheckStop(*t.ThreadT)

	If giStopFlag And *t\silent = 0
		ProcedureReturn 1
	EndIf

	If *t\nodeLimit And *t\nodes >= *t\nodeLimit

		If *t\silent = 0
			giStopFlag = 1
		EndIf

		ProcedureReturn 1
	EndIf

	If *t\id = 0 And *t\silent = 0 And (*t\nodes & 1023) = 0 And gqHardT And giPondering = 0

		If qNowMs() - gqStartT >= gqHardT
			giStopFlag = 1
			ProcedureReturn 1
		EndIf

	EndIf

	ProcedureReturn 0
EndProcedure


Procedure.i iScoreFromTT(s.i, iPly.i)

	If s >= #MATEIN
		ProcedureReturn s - iPly
	EndIf

	If s <= -#MATEIN
		ProcedureReturn s + iPly
	EndIf

	ProcedureReturn s
EndProcedure


Procedure.i iContCorrIdx(*pSs.StackT, *p.PosT)
	Protected *pS1.StackT = *pSs - SizeOf(StackT), *pS2.StackT = *pS1 - SizeOf(StackT)

	If *pS1\move = 0 Or *pS2\move = 0
		ProcedureReturn 0
	EndIf

	; previous move's destination holds its piece; the one before is reduced to type+square
	ProcedureReturn (((*p\b[(*pS1\move >> 6) & 63] % 12) * 64) + ((*pS1\move >> 6) & 63)) * 768 + (((*p\b[(*pS2\move >> 6) & 63] % 12) * 64) + ((*pS2\move >> 6) & 63))
EndProcedure


Procedure.i iCorrected(*t.ThreadT, *p.PosT, *pSs.StackT, iEv.i)
	Protected c = *p\stm * 16384, v

	v	= (*t\pcorr[c + (*p\pawnKey & 16383)] * 2)	+ *t\ncorr[c + (*p\npKey[0] & 16383)]	+ *t\ncorr[c + 32768 + (*p\npKey[1] & 16383)]
	v	= v											+ *t\ccorr[iContCorrIdx(*pSs, *p)]
	ProcedureReturn iClamp(iEv + (v / 40), -30000, 30000)
EndProcedure


Procedure UpdCorr(*t.ThreadT, *p.PosT, *pSs.StackT, iDiff.i, iDepth.i)
	Protected c = *p\stm * 16384, b = iClamp(iDiff * iDepth / 8, -256, 256)

	HUpd(@*t\pcorr[c	+ (*p\pawnKey & 16383)], b, 1024)
	HUpd(@*t\ncorr[c	+ (*p\npKey[0] & 16383)], b, 1024)
	HUpd(@*t\ncorr[c	+ 32768	+ (*p\npKey[1] & 16383)], b, 1024)

	c = iContCorrIdx(*pSs, *p)

	If c
		HUpd(@*t\ccorr[c], b, 1024)
	EndIf

EndProcedure


; --------------------------------------------------------------- quiescence
Procedure.i iQSearch(*t.ThreadT, iAlpha.i, iBeta.i, iPly.i)
	Protected *p.PosT = @*t\pos[iPly], *pSs.StackT = @*t\ss[iPly + #SSO], d.TTData, iHit, iTtv = #NONE, iBest, iRaw = #NONE, iFut, m, v, iBm, iChk = Bool(*p\checkers <> 0), iMc, iQs, iPv = Bool(iBeta - iAlpha > 1)

	If iCheckStop(*t) Or iIsDraw(*t, iPly)
		ProcedureReturn 0
	EndIf

	If iPly > *t\sel
		*t\sel = iPly
	EndIf

	If iPly >= #MAXPLY - 2

		If iChk
			ProcedureReturn 0
		EndIf

		ProcedureReturn iEvaluate(*t, iPly)
	EndIf

	iHit = iTTProbe(*t, *p\key, @d)

	If iHit
		iTtv = iScoreFromTT(d\p\score, iPly)

		If iPv = 0

			If (d\p\flags & #B_LOWER And iTtv >= iBeta) Or (d\p\flags & #B_UPPER And iTtv <= iAlpha)
				ProcedureReturn iTtv
			EndIf

		EndIf

	EndIf

	If iChk
		iBest	= -#MATE + iPly
		iFut	= -#INF
		*pSs\ev	= #NONE
		iQs		= 2
	Else
		iQs		= 1

		If iHit And d\p\eval <> #NONE
			iRaw	= d\p\eval
		Else
			iRaw	= iEvaluate(*t, iPly)
		EndIf

		iBest	= iCorrected(*t, *p, *pSs, iRaw)
		*pSs\ev	= iBest

		If iHit And ((d\p\flags & #B_LOWER And iTtv > iBest) Or (d\p\flags & #B_UPPER And iTtv < iBest)) And iTtv > -#MATEIN And iTtv < #MATEIN
			iBest = iTtv
		EndIf

		If iBest >= iBeta

			If iHit = 0
				TTStore(*t, *p\key, 0, iBest, iRaw, 0, #B_LOWER, 0, iPly)
			EndIf

			ProcedureReturn iBest
		EndIf

		If iBest > iAlpha
			iAlpha = iBest
		EndIf

		iFut = iBest + 130
	EndIf

	*pSs\stage	= #ST_TT
	*pSs\ttm	= 0
	*pSs\killer	= 0
	*pSs\nbad	= 0

	If iHit And d\p\move And (iChk Or IsNoisy(d\p\move)) And iIsLegal(*p, d\p\move)
		*pSs\ttm = d\p\move
	EndIf

	Repeat
		m = iNextMove(*t, *p, *pSs, 0, iQs)

		If m = 0
			Break
		EndIf

		iMc + 1

		If iBest > -#MATEIN

			If iChk = 0

				If m & $8000 = 0

					If iFut <= iAlpha And iSee(*p, m, 1) = 0
						iBest = iIMax(iBest, iFut)
						Continue
					EndIf

					If iFut + iPVal(*p\b[(m >> 6) & 63]) <= iAlpha And m >> 12 <> #F_EP
						iBest = iIMax(iBest, iFut + iPVal(*p\b[(m >> 6) & 63]))
						Continue
					EndIf

				EndIf

				If iSee(*p, m, -20) = 0
					Continue
				EndIf

			Else

				If IsNoisy(m) = 0
					Break
				EndIf            ; one good evasion found, skip the quiet ones

			EndIf

		EndIf

		DoMove(*t, *pSs, iPly, m)

		v = -iQSearch(*t, -iBeta, -iAlpha, iPly + 1)

		If iCheckStop(*t)
			ProcedureReturn 0
		EndIf

		If v > iBest
			iBest = v

			If v > iAlpha
				iBm		= m
				iAlpha	= v

				If v >= iBeta
					Break
				EndIf

			EndIf

		EndIf

	ForEver

	If iBest >= iBeta
		v	= #B_LOWER
	Else
		v	= #B_UPPER
	EndIf

	TTStore(*t, *p\key, iBm, iBest, iRaw, 0, v, 0, iPly)
	ProcedureReturn iBest
EndProcedure


; --------------------------------------------------------------- main search
Procedure.i iSearch2(*t.ThreadT, iAlpha.i, iBeta.i, iDepth.i, iPly.i, iCut.i)
	Protected *p.PosT	= @*t\pos[iPly], *pSs.StackT = @*t\ss[iPly + #SSO], *pS1.StackT = *pSs - SizeOf(StackT), *pS2.StackT = *pS1 - SizeOf(StackT), *pN1.StackT = *pSs + SizeOf(StackT)
	Protected iPv		= Bool(iBeta - iAlpha > 1), iChk = Bool(*p\checkers <> 0), iEx, d.TTData, iHit, iTtv = #NONE, iTtm, iTtpv, iRaw = #NONE, iEv, iEst, iImp, iBest = -#INF, iBm, iA0 = iAlpha
	Protected m, v, r, iNd, iExt, iMc, iNq, iNc, iQuiet, h, iSkipQ, iNonpawn, i, iSb, iLd, b, iRi = -1, qN0.q, iPb, iTtnoisy, iOpw, iGchk

	If iDepth <= 0
		ProcedureReturn iQSearch(*t, iAlpha, iBeta, iPly)
	EndIf

	If iDepth >= #MAXPLY
		iDepth = #MAXPLY - 1
	EndIf

	iEx				= *pSs\excl
	*t\pvn[iPly]	= 0

	If iCheckStop(*t)
		ProcedureReturn 0
	EndIf

	If iPly

		If iPly > *t\sel
			*t\sel = iPly
		EndIf

		If iIsDraw(*t, iPly)
			ProcedureReturn 0
		EndIf

		If iPly >= #MAXPLY - 2

			If iChk
				ProcedureReturn 0
			EndIf

			ProcedureReturn iEvaluate(*t, iPly)
		EndIf

		iAlpha	= iIMax(iAlpha,	-#MATE + iPly)
		iBeta	= iIMin(iBeta,	#MATE - iPly - 1)

		If iAlpha >= iBeta
			ProcedureReturn iAlpha
		EndIf

		iA0 = iAlpha
	EndIf

	If iEx = 0
		iHit = iTTProbe(*t, *p\key, @d)

		If iHit
			iTtv = iScoreFromTT(d\p\score, iPly)

			If d\p\move And iIsLegal(*p, d\p\move)
				iTtm = d\p\move
			EndIf

		EndIf

		If iPly = 0 And *t\rootDepth > 1
			iTtm = *t\rm[*t\pvIdx]\m
		EndIf

		iTtpv		= iPv | ((d\p\flags >> 2) & 1)
		iTtnoisy	= Bool(IsNoisy(iTtm))

		If iPv = 0 And iHit And d\p\depth >= iDepth And *p\fifty < 90

			If (d\p\flags & #B_LOWER And iTtv >= iBeta) Or (d\p\flags & #B_UPPER And iTtv <= iAlpha)

				If iTtm And iTtnoisy = 0 And iTtv >= iBeta
					UpdQuiet(*t, *p, *pSs, iTtm, iIMin(120 * iDepth, 1200))
				EndIf

				ProcedureReturn iTtv
			EndIf

		EndIf

	EndIf

	*pN1\excl		= 0
	*pN1\killer		= 0
	*pN1\cutoffs	= 0
	iNonpawn		= Bool(*p\c[*p\stm] & ~(*p\t[#P] | *p\t[#K]))

	; static evaluation
	If iChk
		iEv		= #NONE
		iEst	= #NONE
		*pSs\ev	= #NONE
	Else

		If iEx
			iEv		= *pSs\ev
			iEst	= iEv
		Else

			If iHit And d\p\eval <> #NONE
				iRaw	= d\p\eval
			Else
				iRaw	= iEvaluate(*t, iPly)

				If iHit = 0
					TTStore(*t, *p\key, 0, -#INF, iRaw, -2, 0, iTtpv, 0)
				EndIf

			EndIf

			iEv		= iCorrected(*t, *p, *pSs, iRaw)
			*pSs\ev	= iEv
			iEst	= iEv

			If iHit And ((d\p\flags & #B_LOWER And iTtv > iEv) Or (d\p\flags & #B_UPPER And iTtv < iEv))
				iEst = iTtv
			EndIf

		EndIf

		If *pS2\ev <> #NONE
			iImp	= Bool(iEv > *pS2\ev)
		Else
			*pS2	= *pS2 - (2 * SizeOf(StackT))

			If *pS2\ev <> #NONE
				iImp	= Bool(iEv > *pS2\ev)
			Else
				iImp	= 1
			EndIf

		EndIf

		iOpw = Bool(*pS1\ev <> #NONE And iEv > -*pS1\ev)      ; opponent's last move made things worse for them
	EndIf

	; node level pruning (off for "go mate": it hides quiet sacrifices)
	If iPv = 0 And iChk = 0 And iEx = 0 And gstLim\mate = 0

		If iDepth <= 9 And iEst < #MATEIN And iBeta > -#MATEIN And iEst - (60 * (iDepth - iImp)) - (20 * (1 - iOpw)) + 10 >= iBeta And (iTtm = 0 Or iTtnoisy)
			ProcedureReturn iBeta + ((iEst - iBeta) / 3)
		EndIf

		If iDepth <= 4 And iEst + 220 + (230 * iDepth * iDepth) <= iAlpha And iAlpha < #MATEIN
			v = iQSearch(*t, iAlpha, iAlpha + 1, iPly)

			If v <= iAlpha
				ProcedureReturn v
			EndIf

		EndIf

		If iCut And iDepth >= 3 And *pS1\move And iEst >= iBeta And iEv >= iBeta - (18 * iDepth) + 130 And iNonpawn And iBeta > -#MATEIN And iPly >= *t\nmpMin
			r			= 4 + (iDepth / 3) + iIMin((iEst - iBeta) / 200, 3)
			*pSs\move	= 0
			*pSs\ch		= @*t\cont[768 * 768]

			MakeNull(*p, @*t\pos[iPly + 1])

			*t\ok[(iPly * 2)	+ 2]			= 0
			*t\ok[(iPly * 2)	+ 3]			= 0
			*t\keys[*t\base		+ iPly	+ 1]	= *t\pos[iPly	+ 1]\key
			Prefetch(*t, *t\pos[iPly + 1]\key)
			*t\nodes + 1
			v									= -iSearch2(*t, -iBeta, -iBeta + 1, iDepth - r, iPly + 1, 0)

			If iCheckStop(*t)
				ProcedureReturn 0
			EndIf

			If v >= iBeta

				If v >= #MATEIN
					v = iBeta
				EndIf

				If iDepth < 15 Or *t\nmpMin
					ProcedureReturn v
				EndIf

				*t\nmpMin	= iPly + ((iDepth - r) * 3 / 4)
				iSb			= iSearch2(*t, iBeta - 1, iBeta, iDepth - r, iPly, 0)
				*t\nmpMin	= 0

				If iSb >= iBeta
					ProcedureReturn v
				EndIf

			EndIf

		EndIf

		iPb = iBeta + 190 - (iImp * 50)

		If iDepth >= 5 And iBeta < #MATEIN And iBeta > -#MATEIN And (iHit = 0 Or d\p\depth < iDepth - 3 Or iTtv >= iPb)
			*pSs\stage	= #ST_TT
			*pSs\ttm	= 0
			*pSs\nbad	= 0

			If iTtnoisy
				*pSs\ttm = iTtm
			EndIf

			Repeat
				m = iNextMove(*t, *p, *pSs, 1, 1)

				If m = 0
					Break
				EndIf

				If iSee(*p, m, iPb - iEv) = 0
					Continue
				EndIf

				DoMove(*t, *pSs, iPly, m)

				v = -iQSearch(*t, -iPb, -iPb + 1, iPly + 1)

				If v >= iPb
					v = -iSearch2(*t, -iPb, -iPb + 1, iDepth - 4, iPly + 1, iCut ! 1)
				EndIf

				If iCheckStop(*t)
					ProcedureReturn 0
				EndIf

				If v >= iPb
					TTStore(*t, *p\key, m, v, iRaw, iDepth - 3, #B_LOWER, iTtpv, iPly)
					ProcedureReturn v
				EndIf

			ForEver

		EndIf

	EndIf

	If iDepth >= 4 And iTtm = 0 And (iPv Or iCut) And iEx = 0
		iDepth - 1
	EndIf

	*pSs\stage	= #ST_TT
	*pSs\ttm	= iTtm
	*pSs\nbad	= 0

	If iEx
		*pSs\ttm = 0
	EndIf

	Repeat
		m = iNextMove(*t, *p, *pSs, iSkipQ, 0)

		If m = 0
			Break
		EndIf

		If m = iEx
			Continue
		EndIf

		If iPly = 0
			iRi = -1

			For i = *t\pvIdx To *t\nrm - 1

				If *t\rm[i]\m = m
					iRi = i
					Break
				EndIf

			Next

			If iRi < 0
				Continue
			EndIf

			qN0 = *t\nodes
		EndIf

		iMc + 1

		iQuiet = Bool(IsNoisy(m) = 0)

		If iQuiet
			h	= iQuietHist(*t, *p, *pSs, m)
		Else
			h	= *t\cap[iCapIdx(*p, m)] * 2
		EndIf

		r = garr_Lmr((iIMin(iDepth, 63) * 64) + iIMin(iMc, 63))

		; move level pruning
		If iPly And iBest > -#MATEIN And iNonpawn And gstLim\mate = 0
			iLd = iIMax(iDepth - 1 - ((r - (h / 10)) / 1024), 0)

			If iQuiet

				If iSkipQ = 0 And iMc >= (4 + (iDepth * iDepth)) / (2 - iImp)
					iSkipQ = 1
				EndIf

				If iChk = 0 And iLd <= 8 And iEv + 60 + (75 * iLd) <= iAlpha

					If iBest < iEv + 60 + (75 * iLd) And iBest > -#MATEIN And iAlpha < #MATEIN
						iBest = iIMax(iBest, iIMin(iAlpha, iEv + 60 + (75 * iLd)))
					EndIf

					iSkipQ = 1
					Continue
				EndIf

				If iLd <= 5 And h < -4500 * iDepth
					Continue
				EndIf

				If iSee(*p, m, -24 * iLd * iLd) = 0
					Continue
				EndIf

			Else

				If iSee(*p, m, -95 * iDepth - (h / 64)) = 0
					Continue
				EndIf

			EndIf

		EndIf

		; extensions

		iExt = 0

		If iPly And m = iTtm And iEx = 0 And iDepth >= 5 And d\p\depth >= iDepth - 3 And d\p\flags & #B_LOWER And iTtv < #MATEIN And iTtv > -#MATEIN And iPly < *t\rootDepth * 2
			iSb			= iTtv - (iDepth * (1 + Bool(iTtpv And iPv = 0)))
			*pSs\excl	= m
			v			= iSearch2(*t, iSb - 1, iSb, (iDepth - 1) / 2, iPly, iCut)
			*pSs\excl	= 0

			If iCheckStop(*t)
				ProcedureReturn 0
			EndIf

			If v < iSb
				iExt = 1

				If iPv = 0 And v < iSb - 15
					iExt = 2

					If iQuiet And v < iSb - 90
						iExt = 3
					EndIf

				EndIf

			ElseIf v >= iBeta And v < #MATEIN And v > -#MATEIN
				ProcedureReturn v                            ; multi-cut
			ElseIf iTtv >= iBeta
				iExt	= -3
			ElseIf iCut
				iExt	= -2
			EndIf

			*pSs\stage		= #ST_GENC
			*pSs\ttm		= iTtm
			*pSs\nbad		= 0
			*pN1\cutoffs	= 0
		EndIf

		DoMove(*t, *pSs, iPly, m)

		iGchk	= Bool(*t\pos[iPly + 1]\checkers <> 0)
		iNd		= iDepth - 1 + iExt

		If iDepth >= 2 And iMc > 1 + Bool(iPly = 0) And gstLim\mate = 0

			If iQuiet = 0
				r = r * 2 / 3
			EndIf

			r + ((1 - iImp) * 700)

			If iCut
				r + 1700
			EndIf

			If iTtpv
				r - 900

				If iPv
					r - 700
				EndIf

			EndIf

			If iTtnoisy And iQuiet
				r + 700
			EndIf

			If iGchk
				r - 800
			EndIf

			If m = *pSs\killer
				r - 900
			EndIf

			If *pN1\cutoffs > 3
				r + 700
			EndIf

			r - (h / 6)
			b	= iClamp(iNd - (r / 1024), 1, iNd + Bool(iPv))
			v	= -iSearch2(*t, -iAlpha - 1, -iAlpha, b, iPly + 1, 1)

			If v > iAlpha And b < iNd

				If v > iBest + 45 + (2 * iNd)
					iNd + 1
				ElseIf v < iBest + 8
					iNd - 1
				EndIf

				If b < iNd
					v = -iSearch2(*t, -iAlpha - 1, -iAlpha, iNd, iPly + 1, iCut ! 1)
				EndIf

				If iQuiet
					UpdCont(*pSs, (*p\b[m & 63] * 64) + ((m >> 6) & 63), iIMin(150 * iDepth, 1500) * (Bool(v > iAlpha) * 2 - 1))
				EndIf

			EndIf

		ElseIf iPv = 0 Or iMc > 1
			v = -iSearch2(*t, -iAlpha - 1, -iAlpha, iNd, iPly + 1, iCut ! 1)
		EndIf

		If iPv And (iMc = 1 Or v > iAlpha)
			v = -iSearch2(*t, -iBeta, -iAlpha, iNd, iPly + 1, 0)
		EndIf

		If iCheckStop(*t)
			ProcedureReturn 0
		EndIf

		If iPly = 0
			*t\rm[iRi]\nodes + *t\nodes - qN0

			If iMc = 1 Or v > iAlpha
				*t\rm[iRi]\score	= v
				*t\rm[iRi]\sel		= *t\sel
				*t\rm[iRi]\pv[0]	= m
				*t\rm[iRi]\pvn		= 1 + *t\pvn[1]

				For i = 0 To *t\pvn[1] - 1
					*t\rm[iRi]\pv[i + 1] = *t\pv[(#MAXPLY + 8) + i]
				Next

			Else
				*t\rm[iRi]\score = -#INF
			EndIf

		EndIf

		If v > iBest
			iBest = v

			If v > iAlpha
				iBm = m

				If iPv And iPly
					*t\pv[iPly * (#MAXPLY + 8)]	= m
					*t\pvn[iPly]				= iIMin(1 + *t\pvn[iPly + 1], #MAXPLY - iPly)
					CopyMemory(@*t\pv[(iPly + 1) * (#MAXPLY + 8)], @*t\pv[(iPly * (#MAXPLY + 8)) + 1], (*t\pvn[iPly] - 1) * 4)
				EndIf

				If v >= iBeta
					*pSs\cutoffs + 1
					Break
				EndIf

				iAlpha = v

				If iDepth > 3 And iDepth < 13 And v < #MATEIN And v > -#MATEIN
					iDepth - 1
				EndIf

			EndIf

		EndIf

		If m <> iBm

			If iQuiet

				If iNq < 64
					*pSs\tq[iNq] = m

					iNq + 1
				EndIf

			ElseIf iNc < 32
				*pSs\tc[iNc] = m

				iNc + 1
			EndIf

		EndIf

	ForEver

	If iMc = 0

		If iEx
			ProcedureReturn iAlpha
		EndIf

		If iChk
			ProcedureReturn -#MATE + iPly
		EndIf

		ProcedureReturn 0
	EndIf

	If iBest = -#INF
		iBest = iAlpha
	EndIf

	If iBm And iBest >= iBeta
		b	= iIMin((170 * iDepth) - 60,	1900)
		v	= iIMin((190 * iDepth) - 60,	1700)

		If IsNoisy(iBm) = 0
			*pSs\killer = iBm

			If iDepth > 3 Or iNq > 0
				UpdQuiet(*t, *p, *pSs, iBm, b)
			EndIf

			For i = 0 To iNq - 1
				UpdQuiet(*t, *p, *pSs, *pSs\tq[i], -v)
			Next

		Else
			HUpd(@*t\cap[iCapIdx(*p, iBm)], b, 16384)
		EndIf

		For i = 0 To iNc - 1
			HUpd(@*t\cap[iCapIdx(*p, *pSs\tc[i])], -v, 16384)
		Next

		If iBest < #MATEIN And iBest > -#MATEIN And iPly
			iBest = ((iBest * iDepth) + iBeta) / (iDepth + 1)
		EndIf

	ElseIf iBm = 0 And iPly And *pS1\move And IsNoisy(*pS1\move) = 0

		; the reply list failed: the opponent's quiet move was good

		HUpd(@*t\hist[iHIdx(@*t\pos[iPly - 1], *pS1\move)], iIMin(100 * iDepth, 1000), 16384)
	EndIf

	If iEx = 0

		If iPly Or *t\pvIdx = 0

			If iBest >= iBeta
				b	= #B_LOWER
			ElseIf iBest > iA0 And iPv
				b	= #B_EXACT
			Else
				b	= #B_UPPER
			EndIf

			TTStore(*t, *p\key, iBm, iBest, iRaw, iDepth, b, iTtpv, iPly)
		EndIf

		If iChk = 0 And (iBm = 0 Or IsNoisy(iBm) = 0) And Not (iBest >= iBeta And iBest <= iEv) And Not (iBm = 0 And iBest >= iEv) And iBest < #MATEIN And iBest > -#MATEIN
			UpdCorr(*t, *p, *pSs, iBest - iEv, iDepth)
		EndIf

	EndIf

	ProcedureReturn iBest
EndProcedure


; --------------------------------------------------------------- iterative deepening
Procedure.s sScoreStr(s.i)

	If s >= #MATEIN
		ProcedureReturn "mate " + Str((#MATE - s + 1) / 2)
	EndIf

	If s <= -#MATEIN
		ProcedureReturn "mate " + Str(-(#MATE + s) / 2)
	EndIf

	ProcedureReturn "cp " + Str(s * 100 / 200)
EndProcedure


Procedure.q qTotalNodes()
	Protected i, n.q, *t.ThreadT

	For i = 0 To giOptThreads - 1
		*t = garr_Th(i)
		n + *t\nodes
	Next

	ProcedureReturn n
EndProcedure


Procedure.s sPvStr(*t.ThreadT, i.i)
	Protected *p.PosT = iNeedMem(SizeOf(PosT) * 2), k, s.s, *q.PosT = *p + SizeOf(PosT)

	CopyPos(*p, @*t\pos[0])

	For k = 0 To *t\rm[i]\pvn - 1

		If iIsLegal(*p, *t\rm[i]\pv[k]) = 0
			Break
		EndIf

		s + " " + sMoveStr(*p, *t\rm[i]\pv[k])

		MakeMove(*p, *q, *t\rm[i]\pv[k])

		Swap *p, *q
	Next

	If *p > *q
		*p = *q
	EndIf

	FreeMemory(*p)
	ProcedureReturn s
EndProcedure


Procedure.i iHashFull()
	Protected i, j, n, *c.TTCluster, d.TTData

	For i = 0 To 249
		*c = *gpTT + (i * 64)

		For j = 0 To 3
			d\d = *c\e[j]\dat

			If d\d And d\p\flags >> 3 = giTTGen
				n + 1
			EndIf

		Next

	Next

	ProcedureReturn n
EndProcedure


Procedure PrintInfo(*t.ThreadT, iDepth.i, iIdx.i, iScore.i, sBound.s)
	Protected qMs.q = qNowMs() - gqStartT, n.q = qTotalNodes(), s.s, w.d, l.d

	s = "info depth " + Str(iDepth) + " seldepth " + Str(*t\rm[iIdx]\sel) + " multipv " + Str(iIdx + 1) + " score " + sScoreStr(iScore) + sBound

	If giOptWDL
		w	= 1 / (1 + Exp((190 - iScore) / 110.0))
		l	= 1 / (1 + Exp((190 + iScore) / 110.0))
		s + " wdl " + Str(Int(w * 1000)) + " " + Str(1000 - Int(w * 1000) - Int(l * 1000)) + " " + Str(Int(l * 1000))
	EndIf

	s + " nodes " + Str(n) + " nps " + Str(n * 1000 / iIMax(qMs, 1)) + " hashfull " + Str(iHashFull()) + " tbhits 0 time " + Str(qMs)
	Out(s + " pv" + sPvStr(*t, iIdx))
EndProcedure


Procedure SortRoot(*t.ThreadT, iFrom.i)
	Protected i, j, r.RootMove

	For i = iFrom + 1 To *t\nrm - 1                     ; stable insertion sort
		j = i

		If *t\rm[j]\score > *t\rm[j - 1]\score
			CopyMemory(@*t\rm[i], @r, SizeOf(RootMove))

			While j > iFrom

				If *t\rm[j - 1]\score >= r\score
					Break
				EndIf

				CopyMemory(@*t\rm[j - 1], @*t\rm[j], SizeOf(RootMove))

				j - 1
			Wend

			CopyMemory(@r, @*t\rm[j], SizeOf(RootMove))
		EndIf

	Next

EndProcedure


Procedure Iterate(*t.ThreadT)
	Protected d, a, b, iDelta, v, i, iStable, iLastBest, iMpv, iPrevScore, f.d, iMaxd = #MAXPLY - 8, iFh, qEl.q, iAvg

	*t\nodes		= 0
	*t\doneDepth	= 0
	*t\nmpMin		= 0
	*t\sel			= 0

	For i = 0 To #SSO + #MAXPLY + 7
		*t\ss[i]\move		= 0
		*t\ss[i]\ev			= #NONE
		*t\ss[i]\excl		= 0
		*t\ss[i]\killer		= 0
		*t\ss[i]\cutoffs	= 0
		*t\ss[i]\ch			= @*t\cont[768 * 768]
	Next

	*t\ok[0]			= 0
	*t\ok[1]			= 0
	*t\keys[*t\base]	= *t\pos[0]\key

	If *t\silent = 0

		If gstLim\depth
			iMaxd = iIMin(iMaxd, gstLim\depth)
		EndIf

		iMpv	= iIMin(giOptMultiPV, *t\nrm)
	Else
		iMpv	= 1
	EndIf

	iAvg = #NONE

	For d = 1 To iMaxd
		*t\rootDepth = d

		For i = 0 To *t\nrm - 1
			*t\rm[i]\prev = *t\rm[i]\score
		Next

		For i = 0 To iMpv - 1
			*t\pvIdx	= i
			*t\sel		= 0
			iDelta		= 14
			a			= -#INF
			b			= #INF
			iFh			= 0

			If d >= 5
				iDelta = 12 + (*t\rm[i]\prev * *t\rm[i]\prev / 14000)

				If iDelta > 500
					iDelta = 500
				EndIf

				a	= iIMax(*t\rm[i]\prev - iDelta,	-#INF)
				b	= iIMin(*t\rm[i]\prev + iDelta,	#INF)
			EndIf

			Repeat
				v = iSearch2(*t, a, b, iIMax(d - iFh, 1), 0, 0)

				SortRoot(*t, i)

				If iCheckStop(*t)
					Break 3
				EndIf

				If v <= a
					b	= (a + b) / 2
					a	= iIMax(v - iDelta, -#INF)
					iFh	= 0
				ElseIf v >= b
					b	= iIMin(v + iDelta, #INF)

					If iFh < 3
						iFh + 1
					EndIf

				Else
					Break
				EndIf

				If *t\id = 0 And *t\silent = 0 And iMpv = 1 And qNowMs() - gqStartT > 3000

					If v <= a + iDelta
						PrintInfo(*t, d, i, v, " upperbound")
					Else
						PrintInfo(*t, d, i, v, " lowerbound")
					EndIf

				EndIf

				iDelta + (iDelta / 2)

				If iDelta > 1500
					iDelta	= 2 * #INF
					a		= -#INF
					b		= #INF
				EndIf

			ForEver

		Next

		*t\doneDepth	= d
		*t\bestScore	= *t\rm[0]\score

		If *t\silent

			If *t\softNodes And *t\nodes >= *t\softNodes
				Break
			EndIf

			Continue
		EndIf

		If *t\id
			Continue
		EndIf

		For i = 0 To iMpv - 1
			PrintInfo(*t, d, i, *t\rm[i]\score, "")
		Next

		If gstLim\mate And *t\rm[0]\score >= #MATE - (gstLim\mate * 2)
			Break
		EndIf

		; time management
		If *t\rm[0]\m = iLastBest
			iStable + 1
		Else
			iStable		= 0
			iLastBest	= *t\rm[0]\m
		EndIf

		If gqSoftT And giPondering = 0
			qEl	= qNowMs() - gqStartT
			f	= 1.35 - (0.07 * iIMin(iStable, 9))
			f	= f * (1.75 - (1.15 * *t\rm[0]\nodes / iIMax(*t\nodes, 1)))

			If iPrevScore <> 0 Or d > 1
				f = f * (1 + (iClamp(iPrevScore - *t\rm[0]\score, -10, 40) * 0.012))
			EndIf

			If *t\nrm = 1
				f = f * 0.2
			EndIf

			If qEl >= gqSoftT * f
				Break
			EndIf

		EndIf

		If d = 1
			iPrevScore	= *t\rm[0]\score
		Else
			iPrevScore	= ((iPrevScore * 2) + *t\rm[0]\score) / 3
		EndIf

	Next

EndProcedure


Procedure.i iRootMoves(*t.ThreadT, sFilter.s)
	Protected i, n = iGenMoves(@*t\pos[0], @*t\ss[#SSO]\l[0], 0, #GEN_ALL), m

	*t\nrm = 0

	For i = 0 To n - 1
		m = *t\ss[#SSO]\l[i]\m

		If sFilter <> "" And FindString(sFilter, " " + sMoveStr(@*t\pos[0], m) + " ") = 0
			Continue
		EndIf

		*t\rm[*t\nrm]\m		= m
		*t\rm[*t\nrm]\score	= -#INF
		*t\rm[*t\nrm]\nodes	= 0
		*t\rm[*t\nrm]\pvn	= 1
		*t\rm[*t\nrm]\pv[0]	= m
		*t\nrm + 1
	Next

	ProcedureReturn *t\nrm
EndProcedure


Procedure Helper(*t.ThreadT)
	Iterate(*t)
EndProcedure


Procedure MainSearch(*t.ThreadT)
	Protected i, *b.ThreadT = *t, *h.ThreadT, s.s, q.PosT, m, d.TTData

	If *t\nrm = 0

		If *t\pos[0]\checkers
			Out("info depth 0 score mate 0")
		Else
			Out("info depth 0 score cp 0")
		EndIf

	Else

		For i = 1 To giOptThreads - 1
			garr_ThH(i) = CreateThread(@Helper(), garr_Th(i))
		Next

		Iterate(*t)
	EndIf

	While giStopFlag = 0 And (gstLim\infinite Or giPondering)
		Delay(1)
	Wend   ; the answer may only follow "stop"/"ponderhit"

	giStopFlag = 1

	If *t\nrm = 0
		Out("bestmove 0000")
		ProcedureReturn
	EndIf

	For i = 1 To giOptThreads - 1

		If garr_ThH(i)
			WaitThread(garr_ThH(i))

			garr_ThH(i) = 0
		EndIf

	Next

	If giOptMultiPV = 1

		For i = 1 To giOptThreads - 1
			*h = garr_Th(i)

			If (*h\doneDepth > *b\doneDepth And *h\bestScore >= *b\bestScore) Or (*h\doneDepth >= *b\doneDepth And *h\bestScore > *b\bestScore + 20)
				*b = *h
			EndIf

		Next

		If *b <> *t
			PrintInfo(*b, *b\doneDepth, 0, *b\bestScore, "")
		EndIf

	EndIf

	s = "bestmove " + sMoveStr(@*t\pos[0], *b\rm[0]\m)

	MakeMove(@*t\pos[0], @q, *b\rm[0]\m)

	If *b\rm[0]\pvn > 1
		m	= *b\rm[0]\pv[1]
	ElseIf iTTProbe(*t, q\key, @d)
		m	= d\p\move
	EndIf

	If m And iIsLegal(@q, m)
		s + " ponder " + sMoveStr(@q, m)
	EndIf

	Out(s)
EndProcedure


Procedure ClearThread(*t.ThreadT)
	FillMemory(@*t\hist[0], OffsetOf(ThreadT\keys) - OffsetOf(ThreadT\hist))
EndProcedure


Procedure.i iNewThread(iId2.i)
	Protected *m.Integer = iNeedMem(SizeOf(ThreadT) + 64), *t.ThreadT = (*m + 63) & ~63

	*t\id = iId2
	ProcedureReturn *t
EndProcedure


Procedure SetThreads(n.i)
	Protected i

	giOptThreads = n

	For i = 0 To n - 1

		If garr_Th(i) = 0
			garr_Th(i) = iNewThread(i)
		EndIf

	Next

EndProcedure

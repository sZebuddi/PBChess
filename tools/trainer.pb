; ============================================================================
;  trainer.pb - trains the PBChess network from datagen files (CPU, AVX2, Adam)
;  trainer <out.nnue> <epochs> <threads> <wdl share %> <start net|-> <data files...>
; ============================================================================
EnableExplicit
XIncludeFile "../src/core.pbi"
XIncludeFile "../src/eval.pbi"

Structure TrainRec
	occ.q
	pcs.a[16]
	score.w
	res.a
	stm.a
	pad.l
EndStructure

#NIN	= 768
#BATCH	= 16384

Structure ParF
	ftw.f[#NIN * #H]
	ftb.f[#H]
	outw.f[#BUCKETS * 2 * #H]
	outb.f[#BUCKETS]
EndStructure

#NPAR = (#NIN * #H) + #H + (#BUCKETS * 2 * #H) + #BUCKETS

Structure WorkT
	*g.ParF
	acc.f[2 * #H]
	da.f[2 * #H]
	loss.d
	from.i
	to_.i
	mode.i
	touched.a[#NIN]
EndStructure

Global *P.ParF = AllocateMemory(SizeOf(ParF) + 64), *gpM1.ParF = AllocateMemory(SizeOf(ParF) + 64), *gpM2.ParF = AllocateMemory(SizeOf(ParF) + 64)
Global *gpDat.Integer, gqNRec.q, giNT, gfLambda.f, gfLR.f, gdB1p.d = 1, gdB2p.d = 1
Global Dim W.WorkT(63), Dim garr_SG.i(63), Dim garr_SD.i(63)
Global gqBatchBase.q
Global Dim garr_Perm.l(0)


Procedure.f fRndF(*s.Quad)                          ; -0.06 .. 0.06
	Protected i.i = qShr(qNextRnd(*s), 40) & 65535
	ProcedureReturn ((i / 65535.0) - 0.5) * 0.12
EndProcedure


Procedure.f fSigm(x.f)
	!return 1.0f/(1.0f+__builtin_expf(-v_x));
EndProcedure


Procedure FAdd(*d.Integer, *a.Integer)
	!v8f *d=(v8f*)p_d,*a=(v8f*)p_a; for(int i=0;i<(KH*2);i++) d[i]+=a[i];
EndProcedure


Procedure FCopy(*d.Integer, *a.Integer)
	!v8f *d=(v8f*)p_d,*a=(v8f*)p_a; for(int i=0;i<(KH*2);i++) d[i]=a[i];
EndProcedure


Procedure.f fFOut(*a.Integer, *w.Integer)                             ; sum clamp(a,0,1)^2 * w over 2*H
	!v8f *a=(v8f*)p_a,*w=(v8f*)p_w,z={0},o=z+1.0f,s={0};
	!for(int i=0;i<(KH*4);i++){ v8f x=__builtin_ia32_minps256(__builtin_ia32_maxps256(a[i],z),o); s+=x*x*w[i]; }
	!return s[0]+s[1]+s[2]+s[3]+s[4]+s[5]+s[6]+s[7];
EndProcedure


Procedure FBack(*a.Integer, *w.Integer, *gw.Integer, *da.Integer, g.f)
	!v8f *a=(v8f*)p_a,*w=(v8f*)p_w,*gw=(v8f*)p_gw,*da=(v8f*)p_da,z={0},o=z+1.0f,g=z+v_g;
	!for(int i=0;i<(KH*4);i++){ v8f x=__builtin_ia32_minps256(__builtin_ia32_maxps256(a[i],z),o);
	! gw[i]+=g*x*x;
	! v8i in=(v8i)(a[i]>z)&(v8i)(a[i]<o);
	! da[i]=(v8f)((v8i)(g*2.0f*x*w[i])&in); }
EndProcedure


Procedure Sample(*w.WorkT, *r.TrainRec)
	Protected qBb.q = *r\occ, n, iSq, iPc, iK0, iK1, iM0, iM1, iStm = *r\stm, b, i, *g.ParF = *w\g
	Protected o.f, y.f, t.f, fSc.f, fWd.f, e.f, fGr.f

	Structure IdxT
		f.l[64]
		p.a[32]
		s.a[32]
	EndStructure

	Protected x.IdxT

	While qBb
		iSq = iLsb(qBb)

		qBb & (qBb - 1)

		iPc		= (*r\pcs[n >> 1] >> ((n & 1) * 4)) & 15
		x\p[n]	= iPc
		x\s[n]	= iSq

		If iPc = 5
			iK0	= iSq
		ElseIf iPc = 11
			iK1	= iSq
		EndIf

		n + 1
	Wend

	If iK0 & 4
		iM0 = 7
	EndIf

	If iK1 & 4
		iM1 = 7
	EndIf

	FCopy(@*w\acc[0],	@*P\ftb[0])
	FCopy(@*w\acc[#H],	@*P\ftb[0])

	For i = 0 To n - 1
		iPc			= (x\p[i] * 64) + x\s[i]
		x\f[i]		= iFeatIdx(0,	iPc,	iM0)
		x\f[32 + i]	= iFeatIdx(1,	iPc,	iM1)
		FAdd(@*w\acc[iStm * #H],		@*P\ftw[x\f[i] * #H])
		FAdd(@*w\acc[(1 - iStm) * #H],	@*P\ftw[x\f[32 + i] * #H])
	Next

	b	= (n - 1) / 4
	o	= fFOut(@*w\acc[0], @*P\outw[b * 2 * #H]) + *P\outb[b]
	y	= fSigm(o)
	fSc	= *r\score
	fWd	= *r\res * 0.5

	If iStm
		fSc	= -fSc
		fWd	= 1 - fWd
	EndIf

	t	= (gfLambda * fWd) + ((1 - gfLambda) * fSigm(fSc / #SCALE))
	e	= y - t
	*w\loss + (e * e)

	If *w\mode
		ProcedureReturn
	EndIf

	fGr = 2 * e * y * (1 - y)
	*g\outb[b] + fGr
	FBack(@*w\acc[0], @*P\outw[b * 2 * #H], @*g\outw[b * 2 * #H], @*w\da[0], fGr)
	FAdd(@*g\ftb[0],	@*w\da[0])
	FAdd(@*g\ftb[0],	@*w\da[#H])

	For i = 0 To n - 1
		FAdd(@*g\ftw[x\f[i] * #H],		@*w\da[iStm * #H])
		FAdd(@*g\ftw[x\f[32 + i] * #H],	@*w\da[(1 - iStm) * #H])
	Next

EndProcedure


; Adam on parameters [a,b) after summing the threads' gradients (which are cleared)
Procedure Adam(a.i, b.i)
	Protected *p0.Integer	= *P, *m.Integer = *gpM1, *v.Integer = *gpM2, i, j, lrt.f = gfLR * Sqr(1 - gdB2p) / (1 - gdB1p), iClipA.i = (#NIN * #H) + #H, clipB.i = iClipA + (#BUCKETS * 2 * #H)
	Protected *g0.Integer	= W(0)\g, *gj.Integer

	For j = 1 To giNT - 1
		*gj = W(j)\g
		!float *d=(float*)p_g0,*s=(float*)p_gj;
		!for(quad k=v_a;k<v_b;k++){ d[k]+=s[k]; s[k]=0; }
	Next

	!{ float *p=(float*)p_p0,*m=(float*)p_m,*v=(float*)p_v,*g=(float*)p_g0; float ib=1.0f/16384;
	!for(quad k=v_a;k<v_b;k++){ float x=g[k]*ib; g[k]=0; m[k]=0.9f*m[k]+0.1f*x; v[k]=0.999f*v[k]+0.001f*x*x;
	!  float q=p[k]-v_lrt*m[k]/(__builtin_sqrtf(v[k])+1e-8f);
	!  if(k<v_clipb){ q=q>1.98f?1.98f:q; q=q<-1.98f?-1.98f:q; } p[k]=q; } }
EndProcedure


Procedure Worker(iId2.i)
	Protected i.q, *w.WorkT = @W(iId2), a, b

	Repeat
		WaitSemaphore(garr_SG(iId2))

		Select *w\mode

			Case 0, 1

				For i = *w\from To *w\to_ - 1

					If *w\mode = 0
						Sample(*w, *gpDat + (garr_Perm(i) * SizeOf(TrainRec)))
					Else
						Sample(*w, *gpDat + (i * SizeOf(TrainRec)))
					EndIf

				Next

			Case 2
				a	= (#NPAR / giNT) * iId2
				b	= a + (#NPAR / giNT)

				If iId2 = giNT - 1
					b = #NPAR
				EndIf

				Adam(a, b)

		EndSelect

		SignalSemaphore(garr_SD(iId2))
	ForEver

EndProcedure


Procedure.d dRunAll(iMode, qFrom.q, qCnt.q)
	Protected i, l.d

	For i = 0 To giNT - 1
		W(i)\mode	= iMode
		W(i)\loss	= 0
		W(i)\from	= qFrom	+ (qCnt * i / giNT)
		W(i)\to_	= qFrom	+ (qCnt * (i + 1) / giNT)

		SignalSemaphore(garr_SG(i))
	Next

	For i = 0 To giNT - 1
		WaitSemaphore(garr_SD(i))

		l + W(i)\loss
	Next

	ProcedureReturn l
EndProcedure


Procedure.w wQW(x.f, s.f)
	ProcedureReturn iClamp(Round(x * s, #PB_Round_Nearest), -32000, 32000)
EndProcedure


; a whole file in one go; says so when it can't be written (the training goes on)
Procedure WriteBlock(sFile.s, *pBlock.Integer, iSize.i)
	Protected f = CreateFile(#PB_Any, sFile)

	If f = 0
		PrintN("cannot write " + sFile)
		ProcedureReturn
	EndIf

	If WriteData(f, *pBlock, iSize) <> iSize
		PrintN("not all of " + sFile + " was written")
	EndIf

	CloseFile(f)
EndProcedure


Procedure SaveNet(sFile.s)
	Protected *n.NetT = iNeedMem(SizeOf(NetT)), i

	For i = 0 To (#NIN * #H) - 1
		*n\ftw[i] = wQW(*P\ftw[i], #QA)
	Next

	For i = 0 To #H - 1
		*n\ftb[i] = wQW(*P\ftb[i], #QA)
	Next

	For i = 0 To (#BUCKETS * 2 * #H) - 1
		*n\outw[i] = wQW(*P\outw[i], #QB)
	Next

	For i = 0 To #BUCKETS - 1
		*n\outb[i] = Round(*P\outb[i] * #QA * #QB, #PB_Round_Nearest)
	Next

	WriteBlock(sFile,			*n,	SizeOf(NetT))
	WriteBlock(sFile + ".ckpt",	*P,	SizeOf(ParF))

	FreeMemory(*n)
EndProcedure


OpenConsole()

KeepAwake()   ; no standby while this runs

Define i.q, j.q, f, n.q, gqTot.q, iEpochs = Val(ProgramParameter(1)), gsOut.s = ProgramParameter(0), sStart.s = ProgramParameter(4), qRnd2.q = 88172645463325252
Define qNval.q, qNtr.q, e, b.q, qNb.q, qStep.q, l.d, dVl.d, gqT0.q, fLr0.f = 0.001, x.f

giNT		= Val(ProgramParameter(2))
gfLambda	= Val(ProgramParameter(3)) / 100.0

For i = 5 To CountProgramParameters() - 1
	gqTot + FileSize(ProgramParameter(i))
Next

*gpDat = AllocateMemory(gqTot + 64, #PB_Memory_NoClear)

If *gpDat = 0
	PrintN("out of memory")
	End 1
EndIf

For i = 5 To CountProgramParameters() - 1
	f = ReadFile(#PB_Any, ProgramParameter(i))

	If f = 0
		PrintN("missing " + ProgramParameter(i))
		End 1
	EndIf

	n = Lof(f) & ~31
	ReadData(f, *gpDat + (gqNRec * 32), n)

	CloseFile(f)

	gqNRec + (n / 32)
Next

; drop damaged records

Define k, c, *r.TrainRec, iPc2, iKw, iKb

For i = 0 To gqNRec - 1
	*r	= *gpDat + (i * 32)
	c	= iPopc(*r\occ)
	iKw	= 0
	iKb	= 0

	If c <= 32

		For k = 0 To c - 1
			iPc2 = (*r\pcs[k >> 1] >> ((k & 1) * 4)) & 15

			If iPc2 = 5
				iKw + 1
			ElseIf iPc2 = 11
				iKb + 1
			ElseIf iPc2 > 11
				iKw + 9
			EndIf

		Next

	EndIf

	If iKw = 1 And iKb = 1

		If j <> i
			CopyMemory(*r, *gpDat + (j * 32), 32)
		EndIf

		j + 1
	EndIf

Next

If j < gqNRec
	PrintN("dropped " + Str(gqNRec - j) + " bad records")
EndIf

gqNRec	= j
qNval	= iIMin(gqNRec / 20, 100000)
qNtr	= gqNRec - qNval       ; the last games are held out
PrintN(Str(gqNRec) + " positions, " + Str(qNval) + " held out")
ReDim garr_Perm(qNtr)

For i = 0 To qNtr - 1
	garr_Perm(i) = i
Next

If sStart <> "-"
	f = ReadFile(#PB_Any, sStart)

	If f = 0
		PrintN("no start net")
		End 1
	EndIf

	ReadData(f, *P, SizeOf(ParF))

	CloseFile(f)

	fLr0 = 0.0007
Else

	For i = 0 To (#NIN * #H) - 1
		*P\ftw[i] = fRndF(@qRnd2)
	Next

	For i = 0 To (#BUCKETS * 2 * #H) - 1
		*P\outw[i] = fRndF(@qRnd2)
	Next

EndIf

For i = 0 To giNT - 1
	W(i)\g		= AllocateMemory(SizeOf(ParF) + 64)
	garr_SG(i)	= CreateSemaphore()
	garr_SD(i)	= CreateSemaphore()

	CreateThread(@Worker(), i)
Next

qNb		= qNtr / #BATCH
gqT0	= ElapsedMilliseconds()

For e = 1 To iEpochs

	For i = qNtr - 1 To 1 Step -1                           ; shuffle
		j = qShr(qNextRnd(@qRnd2), 20) % (i + 1)
		Swap garr_Perm(i), garr_Perm(j)
	Next

	l = 0

	For b = 0 To qNb - 1
		qStep + 1
		x		= (1.0 * qStep) / (qNb * iEpochs)
		gfLR	= fLr0 * (0.01 + (0.99 * 0.5 * (1 + Cos(#PI * x)))) * iIMin(qStep, 200) / 200

		gdB1p * 0.9

		gdB2p * 0.999

		l + dRunAll(0, b * #BATCH, #BATCH)

		dRunAll(2, 0, 0)
	Next

	dVl = dRunAll(1, qNtr, qNval) / qNval
	PrintN("epoch " + Str(e) + " train " + StrD(l / (qNb * #BATCH), 6) + " held-out " + StrD(dVl, 6) + " time " + Str((ElapsedMilliseconds() - gqT0) / 1000) + "s")

	SaveNet(gsOut)
Next

End

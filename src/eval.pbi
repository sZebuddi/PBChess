; ============================================================================
;  eval.pbi - neural network evaluation (NNUE) with a hand written fallback
;  Network: (768 king-mirrored inputs -> #H) x 2 perspectives -> 8 output buckets
;  Squared clipped ReLU, 16 bit integers, incrementally updated.
; ============================================================================
CompilerIf Defined(H, #PB_Constant) = 0
	#H		= 512
CompilerEndIf
#QA			= 255
#QB			= 64
#SCALE		= 400
#BUCKETS	= 8
#MAXPLY		= 128

HeaderSection
#define KH 32
EndHeaderSection

; KH above must be #H / 16 (vectors of 16 shorts)
CompilerIf #H <> 512
	CompilerError "set KH in eval.pbi to #H / 16"
CompilerEndIf

Structure NetT
	ftw.w[768 * #H]
	ftb.w[#H]
	outw.w[#BUCKETS * 2 * #H]
	outb.l[#BUCKETS]
EndStructure

Global giNetOK.i, *gpNet.NetT, *gpNetFallback.NetT


Procedure.i iFeatIdx(iPersp.i, iPcsq.i, iMirror.i)       ; pcsq = piece*64 + square

	If iPersp
		iPcsq = (iPcsq ! 56) + 384

		If iPcsq >= 768
			iPcsq - 768
		EndIf

	EndIf

	ProcedureReturn iPcsq ! iMirror
EndProcedure


Procedure VecCopyAdd(*d.Integer, *s.Integer, *a.Integer, *b.Integer)                 ; d = s + a - b
	!v16s *d=(v16s*)p_d,*s=(v16s*)p_s,*a=(v16s*)p_a,*b=(v16s*)p_b;
	!for(int i=0;i<KH;i++) d[i]=s[i]+a[i]-b[i];
EndProcedure


Procedure VecCopyAddSub2(*d.Integer, *s.Integer, *a.Integer, *b.Integer, *c.Integer)         ; d = s + a - b - c
	!v16s *d=(v16s*)p_d,*s=(v16s*)p_s,*a=(v16s*)p_a,*b=(v16s*)p_b,*c=(v16s*)p_c;
	!for(int i=0;i<KH;i++) d[i]=s[i]+a[i]-b[i]-c[i];
EndProcedure


Procedure VecCopy(*d.Integer, *s.Integer)
	!v16s *d=(v16s*)p_d,*s=(v16s*)p_s;
	!for(int i=0;i<KH;i++) d[i]=s[i];
EndProcedure


Procedure VecAdd(*d.Integer, *a.Integer)
	!v16s *d=(v16s*)p_d,*a=(v16s*)p_a;
	!for(int i=0;i<KH;i++) d[i]+=a[i];
EndProcedure


Procedure.i iVecOut(*us.Integer, *them.Integer, *w.Integer)                   ; sum of clamp(x,0,QA)^2 * w
	!v16s *u=(v16s*)p_us,*t=(v16s*)p_them,*w=(v16s*)p_w;
	!v16s z={0}; v16s q=z+(short)255; v8i sum={0};
	!for(int i=0;i<KH;i++){
	!  v16s x=__builtin_ia32_pminsw256(__builtin_ia32_pmaxsw256(u[i],z),q);
	!  sum+=(v8i)__builtin_ia32_pmaddwd256(x*w[i],x);
	!  x=__builtin_ia32_pminsw256(__builtin_ia32_pmaxsw256(t[i],z),q);
	!  sum+=(v8i)__builtin_ia32_pmaddwd256(x*w[i+KH],x);
	!}
	!return (integer)sum[0]+sum[1]+sum[2]+sum[3]+sum[4]+sum[5]+sum[6]+sum[7];
EndProcedure


; ------------------------------------------------ hand written evaluation (used to bootstrap training)
Structure HceT
	mg.l[384]
	eg.l[384]
	adj.q[8]
	passed.q[128]
EndStructure

Global gstHC.HceT


; Note: write no "#CONST << variable" with 64 bit constants, PureBasic 6.50 cuts the constant to 32 bits
Procedure.q qFileBB(f.i)
	Protected b.q = #FILE_A
	ProcedureReturn b << f
EndProcedure


Procedure InitHce()
	Protected s, f, r, iCf, iCr, i, iCen, qRank1.q = #RANK_1

	For s = 0 To 63
		f					= s & 7
		r					= s >> 3
		iCf					= iIMin(f,	7 - f)
		iCr					= iIMin(r,	7 - r)
		iCen				= iCf + iCr
		gstHC\mg[s]			= 82											+ (Bool(iCf = 3) * r * 6)			+ (Bool(iCf = 2) * r * 3)	+ (iIMax(r - 3, 0) * 8) - (Bool(iCf = 3 And r = 1) * 15)
		gstHC\eg[s]			= 100											+ (r * r * 2) - (iCf * 2)
		gstHC\mg[64 + s]	= 310											+ (iCen * 9)						+ (iIMin(r, 5) * 5) - (Bool(iCen < 2) * 25)
		gstHC\eg[64 + s]	= 290											+ (iCen * 8)
		gstHC\mg[128 + s]	= 340											+ (iCen * 4) - (Bool(r = 0) * 14)	+ (Bool(r = 1 And iCf = 1) * 12)
		gstHC\eg[128 + s]	= 305											+ (iCen * 4)
		gstHC\mg[192 + s]	= 470											+ (Bool(r = 6) * 25)				+ (iCf * 4)
		gstHC\eg[192 + s]	= 520											+ (r * 3)
		gstHC\mg[256 + s]	= 1000											+ (iCen * 2) - (Bool(r = 0) * 4)
		gstHC\eg[256 + s]	= 950											+ (iCen * 8)
		gstHC\mg[320 + s]	= (Bool(iCf < 3) * 15) - (Bool(iCf = 3) * 5)	+ (Bool(iCf = 1 And r = 0) * 25) - (r * 25)
		gstHC\eg[320 + s]	= (iCen * 12)									+ (iIMin(r, 5) * 4) - 40
	Next

	For i = 0 To 7
		gstHC\adj[i] = 0

		If i
			gstHC\adj[i] = qFileBB(i - 1)
		EndIf

		If i < 7
			gstHC\adj[i] = gstHC\adj[i] | qFileBB(i + 1)
		EndIf

	Next

	For s = 0 To 63
		f = s & 7

		For i = (s >> 3) + 1 To 7
			gstHC\passed[s] = gstHC\passed[s] | ((gstHC\adj[f] | qFileBB(f)) & (qRank1 << (i * 8)))
		Next

		For i = 0 To (s >> 3) - 1
			gstHC\passed[64 + s] = gstHC\passed[64 + s] | ((gstHC\adj[f] | qFileBB(f)) & (qRank1 << (i * 8)))
		Next

	Next

EndProcedure


Procedure.i iHceEval(*p.PosT)
	Protected c, iSg, iType, qBb.q, s, iRs, iMg, iEg, iPh, qOcc.q = *p\c[0] | *p\c[1], a.q, n, qOwn.q, qOpp.q, qPw.q, qOpw.q, qZone.q, iKa, iKn, r, qSafe.q

	For c = 0 To 1
		iSg		= 1 - (c * 2)
		qOwn	= *p\c[c]
		qOpp	= *p\c[c ! 1]
		qPw		= *p\t[#P] & qOwn
		qOpw	= *p\t[#P] & qOpp
		qZone	= gstTB\king[*p\ksq[c ! 1]]
		iKa		= 0
		iKn		= 0
		qSafe	= ~qOwn & ~qPawnAtts(qOpw, c ! 1)

		For iType = #P To #K
			qBb = *p\t[iType] & qOwn

			While qBb
				s = iLsb(qBb)

				qBb & (qBb - 1)

				iRs = s ! (c * 56)
				iMg + (iSg * gstHC\mg[(iType * 64) + iRs])
				iEg + (iSg * gstHC\eg[(iType * 64) + iRs])

				If iType = #P
					r = iRs >> 3

					If (gstHC\passed[(c * 64) + s] & qOpw) = 0
						iMg + (iSg * r * r * 2)

						iEg + (iSg * ((r * r * 5) + 5))
					EndIf

					If (gstHC\adj[s & 7] & qPw) = 0
						iMg - (iSg * 12)

						iEg - (iSg * 14)
					EndIf

					If qPw & qFileBB(s & 7) & ~(1 << s)
						iMg - (iSg * 5)

						iEg - (iSg * 12)
					EndIf

					If gstTB\pawn[((c ! 1) * 64) + s] & qPw
						iMg + (iSg * 10)

						iEg + (iSg * 6)
					EndIf

				ElseIf iType <> #K
					a	= qPieceAtt(iType, s, qOcc)
					n	= iPopc(a & qSafe)

					Select iType

						Case #N
							iPh + 1

							iMg + (iSg * (n - 4) * 6)

							iEg + (iSg * (n - 4) * 5)

						Case #B
							iPh + 1

							iMg + (iSg * (n - 6) * 6)

							iEg + (iSg * (n - 6) * 6)

						Case #R
							iPh + 2

							iMg + (iSg * (n - 7) * 3)

							iEg + (iSg * (n - 7) * 5)

							If (qPw & qFileBB(s & 7)) = 0
								iMg + (iSg * 15)

								If (qOpw & qFileBB(s & 7)) = 0
									iMg + (iSg * 15)

									iEg + (iSg * 8)
								EndIf

							EndIf

						Case #Q
							iPh + 4

							iMg + (iSg * (n - 14))

							iEg + (iSg * (n - 14) * 3)

					EndSelect

					n = iPopc(a & qZone)

					If n
						iKn + 1

						iKa + (n * (iType + 1))
					EndIf

				EndIf

			Wend

		Next

		If iPopc(*p\t[#B] & qOwn) >= 2
			iMg + (iSg * 25)

			iEg + (iSg * 45)
		EndIf

		If iKn >= 2
			iMg + (iSg * iIMin(iKa * iKa / 2 + (iKn * 10), 350))
		EndIf

		iMg + (iSg * iPopc(gstTB\king[*p\ksq[c]] & qPw) * 9)
	Next

	iPh	= iIMin(iPh, 24)
	n	= ((iMg * iPh) + (iEg * (24 - iPh))) / 24

	If *p\stm
		n = -n
	EndIf

	ProcedureReturn n + 12
EndProcedure

; ============================================================================
;  eval.pbi - neural network evaluation (NNUE) with a hand written fallback
;  Network: (768 king-mirrored inputs -> #H) x 2 perspectives -> 8 output buckets
;  Squared clipped ReLU, 16 bit integers, incrementally updated.
; ============================================================================
CompilerIf Defined(H, #PB_Constant) = 0 : #H = 512 : CompilerEndIf
#QA = 255
#QB = 64
#SCALE = 400
#BUCKETS = 8
#MAXPLY = 128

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

Global NetOK.i, *Net.NetT, *NetFallback.NetT

Procedure.i FeatIdx(persp.i, pcsq.i, mirror.i)       ; pcsq = piece*64 + square
  If persp : pcsq = (pcsq ! 56) + 384 : If pcsq >= 768 : pcsq - 768 : EndIf : EndIf
  ProcedureReturn pcsq ! mirror
EndProcedure

Procedure VecCopyAdd(*d, *s, *a, *b)                 ; d = s + a - b
  !v16s *d=(v16s*)p_d,*s=(v16s*)p_s,*a=(v16s*)p_a,*b=(v16s*)p_b;
  !for(int i=0;i<KH;i++) d[i]=s[i]+a[i]-b[i];
EndProcedure
Procedure VecCopyAddSub2(*d, *s, *a, *b, *c)         ; d = s + a - b - c
  !v16s *d=(v16s*)p_d,*s=(v16s*)p_s,*a=(v16s*)p_a,*b=(v16s*)p_b,*c=(v16s*)p_c;
  !for(int i=0;i<KH;i++) d[i]=s[i]+a[i]-b[i]-c[i];
EndProcedure
Procedure VecCopy(*d, *s)
  !v16s *d=(v16s*)p_d,*s=(v16s*)p_s;
  !for(int i=0;i<KH;i++) d[i]=s[i];
EndProcedure
Procedure VecAdd(*d, *a)
  !v16s *d=(v16s*)p_d,*a=(v16s*)p_a;
  !for(int i=0;i<KH;i++) d[i]+=a[i];
EndProcedure

Procedure.i VecOut(*us, *them, *w)                   ; sum of clamp(x,0,QA)^2 * w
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
Global HC.HceT

; Note: write no "#CONST << variable" with 64 bit constants, PureBasic 6.50 cuts the constant to 32 bits
Procedure.q FileBB(f.i)
  Protected b.q = #FILE_A
  ProcedureReturn b << f
EndProcedure

Procedure InitHce()
  Protected s, f, r, cf, cr, i, cen, rank1.q = #RANK_1
  For s = 0 To 63
    f = s & 7 : r = s >> 3
    cf = IMin(f, 7 - f) : cr = IMin(r, 7 - r) : cen = cf + cr
    HC\mg[s] = 82 + (Bool(cf = 3) * r * 6) + (Bool(cf = 2) * r * 3) + (IMax(r - 3, 0) * 8) - (Bool(cf = 3 And r = 1) * 15)
    HC\eg[s] = 100 + (r * r * 2) - (cf * 2)
    HC\mg[64 + s] = 310 + (cen * 9) + (IMin(r, 5) * 5) - (Bool(cen < 2) * 25)
    HC\eg[64 + s] = 290 + (cen * 8)
    HC\mg[128 + s] = 340 + (cen * 4) - (Bool(r = 0) * 14) + (Bool(r = 1 And cf = 1) * 12)
    HC\eg[128 + s] = 305 + (cen * 4)
    HC\mg[192 + s] = 470 + (Bool(r = 6) * 25) + (cf * 4)
    HC\eg[192 + s] = 520 + (r * 3)
    HC\mg[256 + s] = 1000 + (cen * 2) - (Bool(r = 0) * 4)
    HC\eg[256 + s] = 950 + (cen * 8)
    HC\mg[320 + s] = (Bool(cf < 3) * 15) - (Bool(cf = 3) * 5) + (Bool(cf = 1 And r = 0) * 25) - (r * 25)
    HC\eg[320 + s] = (cen * 12) + (IMin(r, 5) * 4) - 40
  Next
  For i = 0 To 7
    HC\adj[i] = 0
    If i : HC\adj[i] = FileBB(i - 1) : EndIf
    If i < 7 : HC\adj[i] = HC\adj[i] | FileBB(i + 1) : EndIf
  Next
  For s = 0 To 63
    f = s & 7
    For i = (s >> 3) + 1 To 7 : HC\passed[s] = HC\passed[s] | ((HC\adj[f] | FileBB(f)) & (rank1 << (i * 8))) : Next
    For i = 0 To (s >> 3) - 1 : HC\passed[64 + s] = HC\passed[64 + s] | ((HC\adj[f] | FileBB(f)) & (rank1 << (i * 8))) : Next
  Next
EndProcedure

Procedure.i HceEval(*p.PosT)
  Protected c, sg, type, bb.q, s, rs, mg, eg, ph, occ.q = *p\c[0] | *p\c[1], a.q, n, own.q, opp.q, pw.q, opw.q, zone.q, ka, kn, r, safe.q
  For c = 0 To 1
    sg = 1 - (c * 2) : own = *p\c[c] : opp = *p\c[c ! 1]
    pw = *p\t[#P] & own : opw = *p\t[#P] & opp
    zone = TB\king[*p\ksq[c ! 1]] : ka = 0 : kn = 0
    safe = ~own & ~PawnAtts(opw, c ! 1)
    For type = #P To #K
      bb = *p\t[type] & own
      While bb
        s = Lsb(bb) : bb & (bb - 1) : rs = s ! (c * 56)
        mg + (sg * HC\mg[(type * 64) + rs]) : eg + (sg * HC\eg[(type * 64) + rs])
        If type = #P
          r = rs >> 3
          If (HC\passed[(c * 64) + s] & opw) = 0 : mg + (sg * r * r * 2) : eg + (sg * ((r * r * 5) + 5)) : EndIf
          If (HC\adj[s & 7] & pw) = 0 : mg - (sg * 12) : eg - (sg * 14) : EndIf
          If pw & FileBB(s & 7) & ~(1 << s) : mg - (sg * 5) : eg - (sg * 12) : EndIf
          If TB\pawn[((c ! 1) * 64) + s] & pw : mg + (sg * 10) : eg + (sg * 6) : EndIf
        ElseIf type <> #K
          a = PieceAtt(type, s, occ)
          n = Popc(a & safe)
          Select type
            Case #N : ph + 1 : mg + (sg * (n - 4) * 6) : eg + (sg * (n - 4) * 5)
            Case #B : ph + 1 : mg + (sg * (n - 6) * 6) : eg + (sg * (n - 6) * 6)
            Case #R : ph + 2 : mg + (sg * (n - 7) * 3) : eg + (sg * (n - 7) * 5)
              If (pw & FileBB(s & 7)) = 0 : mg + (sg * 15) : If (opw & FileBB(s & 7)) = 0 : mg + (sg * 15) : eg + (sg * 8) : EndIf : EndIf
            Case #Q : ph + 4 : mg + (sg * (n - 14)) : eg + (sg * (n - 14) * 3)
          EndSelect
          n = Popc(a & zone)
          If n : kn + 1 : ka + (n * (type + 1)) : EndIf
        EndIf
      Wend
    Next
    If Popc(*p\t[#B] & own) >= 2 : mg + (sg * 25) : eg + (sg * 45) : EndIf
    If kn >= 2 : mg + (sg * IMin(ka * ka / 2 + (kn * 10), 350)) : EndIf
    mg + (sg * Popc(TB\king[*p\ksq[c]] & pw) * 9)
  Next
  ph = IMin(ph, 24)
  n = ((mg * ph) + (eg * (24 - ph))) / 24
  If *p\stm : n = -n : EndIf
  ProcedureReturn n + 12
EndProcedure

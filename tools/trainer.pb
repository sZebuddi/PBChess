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
#NIN = 768
#BATCH = 16384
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

Global *P.ParF = AllocateMemory(SizeOf(ParF) + 64), *M1.ParF = AllocateMemory(SizeOf(ParF) + 64), *M2.ParF = AllocateMemory(SizeOf(ParF) + 64)
Global *Dat, NRec.q, NT, Lambda.f, LR.f, B1p.d = 1, B2p.d = 1
Global Dim W.WorkT(63), Dim SG.i(63), Dim SD.i(63)
Global Dim Perm.l(0), BatchBase.q

Procedure.f RndF(*s.Quad)                          ; -0.06 .. 0.06
  Protected i.i = Shr(NextRnd(*s), 40) & 65535
  ProcedureReturn ((i / 65535.0) - 0.5) * 0.12
EndProcedure

Procedure.f Sigm(x.f)
  !return 1.0f/(1.0f+__builtin_expf(-v_x));
EndProcedure

Procedure FAdd(*d, *a)
  !v8f *d=(v8f*)p_d,*a=(v8f*)p_a; for(int i=0;i<(KH*2);i++) d[i]+=a[i];
EndProcedure
Procedure FCopy(*d, *a)
  !v8f *d=(v8f*)p_d,*a=(v8f*)p_a; for(int i=0;i<(KH*2);i++) d[i]=a[i];
EndProcedure
Procedure.f FOut(*a, *w)                             ; sum clamp(a,0,1)^2 * w over 2*H
  !v8f *a=(v8f*)p_a,*w=(v8f*)p_w,z={0},o=z+1.0f,s={0};
  !for(int i=0;i<(KH*4);i++){ v8f x=__builtin_ia32_minps256(__builtin_ia32_maxps256(a[i],z),o); s+=x*x*w[i]; }
  !return s[0]+s[1]+s[2]+s[3]+s[4]+s[5]+s[6]+s[7];
EndProcedure
Procedure FBack(*a, *w, *gw, *da, g.f)
  !v8f *a=(v8f*)p_a,*w=(v8f*)p_w,*gw=(v8f*)p_gw,*da=(v8f*)p_da,z={0},o=z+1.0f,g=z+v_g;
  !for(int i=0;i<(KH*4);i++){ v8f x=__builtin_ia32_minps256(__builtin_ia32_maxps256(a[i],z),o);
  ! gw[i]+=g*x*x;
  ! v8i in=(v8i)(a[i]>z)&(v8i)(a[i]<o);
  ! da[i]=(v8f)((v8i)(g*2.0f*x*w[i])&in); }
EndProcedure

Procedure Sample(*w.WorkT, *r.TrainRec)
  Protected bb.q = *r\occ, n, sq, pc, k0, k1, c, m0, m1, stm = *r\stm, b, i, *g.ParF = *w\g
  Protected o.f, y.f, t.f, sc.f, wd.f, e.f, gr.f
  Structure IdxT
    f.l[64]
    p.a[32]
    s.a[32]
  EndStructure
  Protected x.IdxT
  While bb
    sq = Lsb(bb) : bb & (bb - 1)
    pc = (*r\pcs[n >> 1] >> ((n & 1) * 4)) & 15
    x\p[n] = pc : x\s[n] = sq
    If pc = 5 : k0 = sq : ElseIf pc = 11 : k1 = sq : EndIf
    n + 1
  Wend
  If k0 & 4 : m0 = 7 : EndIf
  If k1 & 4 : m1 = 7 : EndIf
  FCopy(@*w\acc[0], @*P\ftb[0]) : FCopy(@*w\acc[#H], @*P\ftb[0])
  For i = 0 To n - 1
    pc = (x\p[i] * 64) + x\s[i]
    x\f[i] = FeatIdx(0, pc, m0) : x\f[32 + i] = FeatIdx(1, pc, m1)
    FAdd(@*w\acc[stm * #H], @*P\ftw[x\f[i] * #H])
    FAdd(@*w\acc[(1 - stm) * #H], @*P\ftw[x\f[32 + i] * #H])
  Next
  b = (n - 1) / 4
  o = FOut(@*w\acc[0], @*P\outw[b * 2 * #H]) + *P\outb[b]
  y = Sigm(o)
  sc = *r\score : wd = *r\res * 0.5
  If stm : sc = -sc : wd = 1 - wd : EndIf
  t = (Lambda * wd) + ((1 - Lambda) * Sigm(sc / #SCALE))
  e = y - t
  *w\loss + (e * e)
  If *w\mode : ProcedureReturn : EndIf
  gr = 2 * e * y * (1 - y)
  *g\outb[b] + gr
  FBack(@*w\acc[0], @*P\outw[b * 2 * #H], @*g\outw[b * 2 * #H], @*w\da[0], gr)
  FAdd(@*g\ftb[0], @*w\da[0]) : FAdd(@*g\ftb[0], @*w\da[#H])
  For i = 0 To n - 1
    FAdd(@*g\ftw[x\f[i] * #H], @*w\da[stm * #H])
    FAdd(@*g\ftw[x\f[32 + i] * #H], @*w\da[(1 - stm) * #H])
  Next
EndProcedure

; Adam on parameters [a,b) after summing the threads' gradients (which are cleared)
Procedure Adam(a.i, b.i)
  Protected *p0 = *P, *m = *M1, *v = *M2, g1.i, i, j, lrt.f = LR * Sqr(1 - B2p) / (1 - B1p), clipA.i = (#NIN * #H) + #H, clipB.i = clipA + (#BUCKETS * 2 * #H)
  Protected *g0 = W(0)\g, *gj
  For j = 1 To NT - 1
    *gj = W(j)\g
    !float *d=(float*)p_g0,*s=(float*)p_gj;
    !for(quad k=v_a;k<v_b;k++){ d[k]+=s[k]; s[k]=0; }
  Next
  !{ float *p=(float*)p_p0,*m=(float*)p_m,*v=(float*)p_v,*g=(float*)p_g0; float ib=1.0f/16384;
  !for(quad k=v_a;k<v_b;k++){ float x=g[k]*ib; g[k]=0; m[k]=0.9f*m[k]+0.1f*x; v[k]=0.999f*v[k]+0.001f*x*x;
  !  float q=p[k]-v_lrt*m[k]/(__builtin_sqrtf(v[k])+1e-8f); 
  !  if(k<v_clipb){ q=q>1.98f?1.98f:q; q=q<-1.98f?-1.98f:q; } p[k]=q; } }
EndProcedure

Procedure Worker(id.i)
  Protected i.q, *w.WorkT = @W(id), a, b
  Repeat
    WaitSemaphore(SG(id))
    Select *w\mode
      Case 0, 1
        For i = *w\from To *w\to_ - 1
          If *w\mode = 0
            Sample(*w, *Dat + (Perm(i) * SizeOf(TrainRec)))
          Else
            Sample(*w, *Dat + (i * SizeOf(TrainRec)))
          EndIf
        Next
      Case 2
        a = (#NPAR / NT) * id : b = a + (#NPAR / NT) : If id = NT - 1 : b = #NPAR : EndIf
        Adam(a, b)
    EndSelect
    SignalSemaphore(SD(id))
  ForEver
EndProcedure

Procedure.d RunAll(mode, from.q, cnt.q)
  Protected i, l.d
  For i = 0 To NT - 1
    W(i)\mode = mode : W(i)\loss = 0 : W(i)\from = from + (cnt * i / NT) : W(i)\to_ = from + (cnt * (i + 1) / NT)
    SignalSemaphore(SG(i))
  Next
  For i = 0 To NT - 1 : WaitSemaphore(SD(i)) : l + W(i)\loss : Next
  ProcedureReturn l
EndProcedure

Procedure.w QW(x.f, s.f)
  ProcedureReturn Clamp(Round(x * s, #PB_Round_Nearest), -32000, 32000)
EndProcedure
Procedure SaveNet(file.s)
  Protected *n.NetT = AllocateMemory(SizeOf(NetT)), i, f
  For i = 0 To (#NIN * #H) - 1 : *n\ftw[i] = QW(*P\ftw[i], #QA) : Next
  For i = 0 To #H - 1 : *n\ftb[i] = QW(*P\ftb[i], #QA) : Next
  For i = 0 To (#BUCKETS * 2 * #H) - 1 : *n\outw[i] = QW(*P\outw[i], #QB) : Next
  For i = 0 To #BUCKETS - 1 : *n\outb[i] = Round(*P\outb[i] * #QA * #QB, #PB_Round_Nearest) : Next
  f = CreateFile(#PB_Any, file) : WriteData(f, *n, SizeOf(NetT)) : CloseFile(f)
  f = CreateFile(#PB_Any, file + ".ckpt") : WriteData(f, *P, SizeOf(ParF)) : CloseFile(f)
  FreeMemory(*n)
EndProcedure

OpenConsole()
KeepAwake()   ; no standby while this runs
Define i.q, j.q, f, n.q, tot.q, epochs = Val(ProgramParameter(1)), out.s = ProgramParameter(0), start.s = ProgramParameter(4), rnd.q = 88172645463325252
Define nval.q, ntr.q, e, b.q, nb.q, step_.q, l.d, vl.d, t0.q, lr0.f = 0.001, x.f, fs.s
NT = Val(ProgramParameter(2)) : Lambda = Val(ProgramParameter(3)) / 100.0
For i = 5 To CountProgramParameters() - 1 : tot + FileSize(ProgramParameter(i)) : Next
*Dat = AllocateMemory(tot + 64, #PB_Memory_NoClear)
If *Dat = 0 : PrintN("out of memory") : End 1 : EndIf
For i = 5 To CountProgramParameters() - 1
  f = ReadFile(#PB_Any, ProgramParameter(i)) : If f = 0 : PrintN("missing " + ProgramParameter(i)) : End 1 : EndIf
  n = Lof(f) & ~31 : ReadData(f, *Dat + (NRec * 32), n) : CloseFile(f) : NRec + (n / 32)
Next
; drop damaged records
Define k, c, *r.TrainRec, pc, kw, kb
For i = 0 To NRec - 1
  *r = *Dat + (i * 32) : c = Popc(*r\occ) : kw = 0 : kb = 0
  If c <= 32
    For k = 0 To c - 1
      pc = (*r\pcs[k >> 1] >> ((k & 1) * 4)) & 15
      If pc = 5 : kw + 1 : ElseIf pc = 11 : kb + 1 : ElseIf pc > 11 : kw + 9 : EndIf
    Next
  EndIf
  If kw = 1 And kb = 1
    If j <> i : CopyMemory(*r, *Dat + (j * 32), 32) : EndIf
    j + 1
  EndIf
Next
If j < NRec : PrintN("dropped " + Str(NRec - j) + " bad records") : EndIf
NRec = j
nval = IMin(NRec / 20, 100000) : ntr = NRec - nval       ; the last games are held out
PrintN(Str(NRec) + " positions, " + Str(nval) + " held out")
ReDim Perm(ntr)
For i = 0 To ntr - 1 : Perm(i) = i : Next
If start <> "-"
  f = ReadFile(#PB_Any, start) : If f = 0 : PrintN("no start net") : End 1 : EndIf
  ReadData(f, *P, SizeOf(ParF)) : CloseFile(f) : lr0 = 0.0007
Else
  For i = 0 To (#NIN * #H) - 1 : *P\ftw[i] = RndF(@rnd) : Next
  For i = 0 To (#BUCKETS * 2 * #H) - 1 : *P\outw[i] = RndF(@rnd) : Next
EndIf
For i = 0 To NT - 1
  W(i)\g = AllocateMemory(SizeOf(ParF) + 64) : SG(i) = CreateSemaphore() : SD(i) = CreateSemaphore() : CreateThread(@Worker(), i)
Next
nb = ntr / #BATCH
t0 = ElapsedMilliseconds()
For e = 1 To epochs
  For i = ntr - 1 To 1 Step -1                           ; shuffle
    j = Shr(NextRnd(@rnd), 20) % (i + 1) : Swap Perm(i), Perm(j)
  Next
  l = 0
  For b = 0 To nb - 1
    step_ + 1
    x = (1.0 * step_) / (nb * epochs)
    LR = lr0 * (0.01 + (0.99 * 0.5 * (1 + Cos(#PI * x)))) * IMin(step_, 200) / 200
    B1p * 0.9 : B2p * 0.999
    l + RunAll(0, b * #BATCH, #BATCH)
    RunAll(2, 0, 0)
  Next
  vl = RunAll(1, ntr, nval) / nval
  PrintN("epoch " + Str(e) + " train " + StrD(l / (nb * #BATCH), 6) + " held-out " + StrD(vl, 6) + " time " + Str((ElapsedMilliseconds() - t0) / 1000) + "s")
  SaveNet(out)
Next
End

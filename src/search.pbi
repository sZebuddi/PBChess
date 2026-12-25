; ============================================================================
;  search.pbi - transposition table, move ordering, alpha-beta search, SMP
; ============================================================================
#MATE = 32000
#MATEIN = 31000                                      ; scores beyond this are mates
#INF = 32100
#NONE = 32101
#SSO = 8                                             ; stack offset so ply-6 is always valid

#B_UPPER = 1 : #B_LOWER = 2 : #B_EXACT = 3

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

Global *TT, TTMem, TTN.q, TTGen.i
Global StopFlag.i, Pondering.i, StartT.q, SoftT.q, HardT.q, Lim.LimitsT, QpcF.q
Global OptThreads.i = 1, OptMultiPV.i = 1, OptOverhead.i = 20, OptWDL.i = 0, OptElo.i = 0
Global Dim Lmr.l(64 * 64)
Global Dim Th.i(255)
Global Dim ThH.i(255)
Global OutMutex.i = CreateMutex()

QueryPerformanceFrequency_(@QpcF)
Procedure.q NowMs()
  Protected c.q
  QueryPerformanceCounter_(@c)
  ProcedureReturn c * 1000 / QpcF
EndProcedure

Procedure Out(s.s)
  LockMutex(OutMutex) : PrintN(s) : UnlockMutex(OutMutex)
EndProcedure

Procedure InitSearch()
  Protected d, m
  For d = 1 To 63
    For m = 1 To 63
      Lmr((d * 64) + m) = Int(1024 * (0.75 + (Log(d) * Log(m) / 1.95)))
    Next
  Next
EndProcedure

Procedure.i AllocTT(mb.i)
  Protected n.q = mb * 16384                         ; clusters of 64 bytes
  If TTMem : FreeMemory(TTMem) : TTMem = 0 : EndIf
  TTMem = AllocateMemory((n * 64) + 64)
  While TTMem = 0 And n > 16384
    n = n / 2 : TTMem = AllocateMemory((n * 64) + 64)
  Wend
  *TT = (TTMem + 63) & ~63
  TTN = n
  ProcedureReturn n / 16384
EndProcedure

Procedure Prefetch(*t.ThreadT, key.q)
  Protected *a = *t\tt + (MulHi(key, *t\ttn) * 64)
  !__builtin_prefetch(p_a);
EndProcedure

Procedure.i TTProbe(*t.ThreadT, key.q, *d.TTData)
  Protected *c.TTCluster = *t\tt + (MulHi(key, *t\ttn) * 64), i, d.q
  For i = 0 To 3
    d = *c\e[i]\dat
    If (*c\e[i]\key ! d) = key And d : *d\d = d : ProcedureReturn 1 : EndIf
  Next
  *d\d = 0
  ProcedureReturn 0
EndProcedure

Procedure TTStore(*t.ThreadT, key.q, move.i, score.i, ev.i, depth.i, bound.i, pv.i, ply.i)
  Protected *c.TTCluster = *t\tt + (MulHi(key, *t\ttn) * 64), i, d.TTData, o.TTData, *b.TTEntry, worst = 99999, v
  If score >= #MATEIN And score < #INF : score + ply : ElseIf score <= -#MATEIN And score > -#INF : score - ply : EndIf
  For i = 0 To 3
    o\d = *c\e[i]\dat
    If o\d = 0 Or (*c\e[i]\key ! o\d) = key
      *b = @*c\e[i]
      If o\d And bound <> #B_EXACT And o\p\flags >> 3 = TTGen And depth + 4 + (pv * 2) <= o\p\depth : ProcedureReturn : EndIf
      If move = 0 And o\d : move = o\p\move : EndIf
      Break
    EndIf
    v = o\p\depth - (((TTGen - (o\p\flags >> 3)) & 31) * 8)
    If v < worst : worst = v : *b = @*c\e[i] : EndIf
  Next
  d\p\move = move : d\p\score = score : d\p\eval = ev : d\p\depth = depth
  d\p\flags = bound | (pv << 2) | (TTGen << 3)
  *b\dat = d\d
  *b\key = key ! d\d
EndProcedure

; --------------------------------------------------------------- evaluation
Procedure.i PMirror(*p.PosT, persp.i)
  If *p\ksq[persp] & 4 : ProcedureReturn 7 : EndIf
  ProcedureReturn 0
EndProcedure

Procedure AccRefresh(*t.ThreadT, ply.i, persp.i)
  Protected *p.PosT = @*t\pos[ply], *a = @*t\acc[((ply * 2) + persp) * #H], bb.q = *p\c[0] | *p\c[1], s, mir = PMirror(*p, persp)
  VecCopy(*a, @*Net\ftb[0])
  While bb
    s = Lsb(bb) : bb & (bb - 1)
    VecAdd(*a, @*Net\ftw[FeatIdx(persp, (*p\b[s] * 64) + s, mir) * #H])
  Wend
  *t\ok[(ply * 2) + persp] = 1
EndProcedure

Procedure AccStep(*t.ThreadT, ply.i, persp.i)        ; ply from ply-1
  Protected *p.PosT = @*t\pos[ply], *d = @*t\acc[((ply * 2) + persp) * #H], *s = @*t\acc[(((ply - 1) * 2) + persp) * #H], mir = PMirror(*p, persp)
  If *p\nadd = 0
    VecCopy(*d, *s)
  Else
    Protected *a = @*Net\ftw[FeatIdx(persp, *p\add[0], mir) * #H], *b = @*Net\ftw[FeatIdx(persp, *p\sub[0], mir) * #H]
    If *p\nsub = 1
      VecCopyAdd(*d, *s, *a, *b)
    ElseIf *p\nadd = 1
      VecCopyAddSub2(*d, *s, *a, *b, @*Net\ftw[FeatIdx(persp, *p\sub[1], mir) * #H])
    Else
      VecCopyAdd(*d, *s, *a, *b)
      VecCopyAdd(*d, *d, @*Net\ftw[FeatIdx(persp, *p\add[1], mir) * #H], @*Net\ftw[FeatIdx(persp, *p\sub[1], mir) * #H])
    EndIf
  EndIf
  *t\ok[(ply * 2) + persp] = 1
EndProcedure

Procedure.i NnEval(*t.ThreadT, ply.i)
  Protected c, q, *p.PosT = @*t\pos[ply], b, v.q
  For c = 0 To 1
    q = ply
    While *t\ok[(q * 2) + c] = 0
      If q = 0 : q = -1 : Break : EndIf
      If (*t\pos[q]\ksq[c] ! *t\pos[q - 1]\ksq[c]) & 4 : q = -1 : Break : EndIf
      q - 1
    Wend
    If q < 0
      AccRefresh(*t, ply, c)
    Else
      While q < ply : q + 1 : AccStep(*t, q, c) : Wend
    EndIf
  Next
  b = (Popc(*p\c[0] | *p\c[1]) - 1) / 4
  c = *p\stm
  v = VecOut(@*t\acc[((ply * 2) + c) * #H], @*t\acc[((ply * 2) + (c ! 1)) * #H], @*Net\outw[b * 2 * #H])
  v = (v / #QA) + *Net\outb[b]
  ProcedureReturn v * #SCALE / (#QA * #QB)
EndProcedure

; one side has only its king: know the stalemates and dead draws, and how to drive the king to a corner
#LIGHTSQ = $55AA55AA55AA55AA
Procedure.i BareKing(*p.PosT, v.i)
  Structure SmallList
    b.a[2048]
  EndStructure
  Protected l.SmallList, s = Bool(Popc(*p\c[0]) = 1), wk = *p\ksq[1 - s], sk = *p\ksq[s], f = wk & 7, r = wk >> 3, near, lt.q = #LIGHTSQ, lb.q, db.q, x
  If *p\stm <> s And *p\checkers = 0
    If GenMoves(*p, @l, 0, #GEN_ALL) = 0 : ProcedureReturn 0 : EndIf
  EndIf
  If *p\t[#P] : ProcedureReturn v : EndIf
  x = sk & 7 : near = Abs(f - x) : x = sk >> 3 : x = Abs(r - x) : near = IMax(near, x)
  If (*p\t[#Q] | *p\t[#R]) = 0
    lb = *p\t[#B] & lt : db = *p\t[#B] ! lb
    If *p\t[#N] = 0 And (lb = 0 Or db = 0) : ProcedureReturn 0 : EndIf
    If Popc(*p\t[#N]) = 1 And Popc(*p\t[#B]) = 1
      If *p\t[#B] & lt : f = 7 - f : EndIf
      x = 1500 + (Abs(7 - r - f) * 70) + ((7 - near) * 15)    ; bishop + knight: only the bishop's corners will do
      If *p\stm <> s : x = -x : EndIf
      ProcedureReturn x
    EndIf
  EndIf
  f = IMin(f, 7 - f) : r = IMin(r, 7 - r)
  x = IMax(Abs(v), 1500) + 250 - (((f * f) + (r * r)) * 10) + ((7 - near) * 15)
  If *p\stm <> s : x = -x : EndIf
  ProcedureReturn x
EndProcedure

Procedure.i Evaluate(*t.ThreadT, ply.i)
  Protected *p.PosT = @*t\pos[ply], v, m
  If (*p\t[#P] | *p\t[#B] | *p\t[#R] | *p\t[#Q]) = 0 And Popc(*p\t[#N]) <= 2 : ProcedureReturn 0 : EndIf   ; knights alone cannot force mate
  If NetOK : v = NnEval(*t, ply) : Else : v = HceEval(*p) : EndIf
  If *t\silent <> 2                                  ; 2 = raw scores for training data
    m = (Popc(*p\t[#P]) * 1) + ((Popc(*p\t[#N]) + Popc(*p\t[#B])) * 3) + (Popc(*p\t[#R]) * 5) + (Popc(*p\t[#Q]) * 9)
    v = v * (220 + m) / 280
  EndIf
  If (*p\c[0] & (*p\c[0] - 1)) = 0 Or (*p\c[1] & (*p\c[1] - 1)) = 0 : ProcedureReturn BareKing(*p, v) : EndIf   ; not faded: shuffling would look as good as progress
  v = v * (220 - *p\fifty) / 220
  ProcedureReturn Clamp(v, -29000, 29000)
EndProcedure

; --------------------------------------------------------------- static exchange
Procedure.i PVal(type.i)
  Select type
    Case 0, 6 : ProcedureReturn 100
    Case 1, 7 : ProcedureReturn 320
    Case 2, 8 : ProcedureReturn 330
    Case 3, 9 : ProcedureReturn 500
    Case 4, 10 : ProcedureReturn 950
  EndSelect
  ProcedureReturn 0
EndProcedure

Procedure.i See(*p.PosT, m.i, thr.i)                 ; is the exchange worth at least thr?
  Protected from = m & 63, to_ = (m >> 6) & 63, fl = m >> 12, v, occ.q, att.q, stm, sa.q, bb.q, type, res = 1, diag.q, orth.q
  If fl = #F_OO Or fl = #F_OOO : ProcedureReturn Bool(thr <= 0) : EndIf
  v = -thr
  If fl = #F_EP : v + 100 : Else : v + PVal(*p\b[to_]) : EndIf
  If fl & #F_PROMO : v + PVal((fl & 3) + 1) - 100 : EndIf
  If v < 0 : ProcedureReturn 0 : EndIf
  If fl & #F_PROMO : v = PVal((fl & 3) + 1) - v : Else : v = PVal(*p\b[from]) - v : EndIf
  If v <= 0 : ProcedureReturn 1 : EndIf
  occ = (*p\c[0] | *p\c[1]) & ~(1 << from) | (1 << to_)
  If fl = #F_EP : occ = occ ! (1 << (to_ ! 8)) : EndIf
  diag = *p\t[#B] | *p\t[#Q] : orth = *p\t[#R] | *p\t[#Q]
  att = AttackersTo(*p, to_, occ) & occ
  stm = *p\stm
  Repeat
    stm = stm ! 1
    att = att & occ
    sa = att & *p\c[stm]
    If sa = 0 : Break : EndIf
    res = res ! 1
    For type = #P To #K
      bb = sa & *p\t[type]
      If bb : Break : EndIf
    Next
    If type = #K
      If att & *p\c[stm ! 1] : res = res ! 1 : EndIf
      Break
    EndIf
    v = PVal(type) - v
    If v < res : Break : EndIf
    occ = occ ! (bb & -bb)
    If type = #P Or type = #B Or type = #Q : att = att | (BishopAtt(to_, occ) & diag) : EndIf
    If type = #R Or type = #Q : att = att | (RookAtt(to_, occ) & orth) : EndIf
  ForEver
  ProcedureReturn res
EndProcedure

; --------------------------------------------------------------- histories and move picking
Procedure HUpd(*w.Word, b.i, mx.i)
  Protected h = *w\w, ab = b
  If ab < 0 : ab = -ab : EndIf
  *w\w = h + b - (h * ab / mx)
EndProcedure

Procedure.i HIdx(*p.PosT, m.i)
  ProcedureReturn (((*p\stm * 4) + ((Shr(*p\threats, m & 63) & 1) * 2) + (Shr(*p\threats, (m >> 6) & 63) & 1)) * 4096) + (m & 4095)
EndProcedure

Procedure.i CapIdx(*p.PosT, m.i)
  Protected c = *p\b[(m >> 6) & 63]
  If c = #EMPTY : c = 6 : If m >> 12 = #F_EP : c = 0 : EndIf : ElseIf c >= 6 : c - 6 : EndIf
  ProcedureReturn (((*p\b[m & 63] * 64) + ((m >> 6) & 63)) * 8) + c
EndProcedure

Procedure.i QuietHist(*t.ThreadT, *p.PosT, *ss.StackT, m.i)
  Protected i = (*p\b[m & 63] * 64) + ((m >> 6) & 63), *s1.StackT = *ss - SizeOf(StackT), *s2.StackT = *s1 - SizeOf(StackT)
  ProcedureReturn *t\hist[HIdx(*p, m)] + *s1\ch\w[i] + *s2\ch\w[i]
EndProcedure

Procedure UpdCont(*ss.StackT, i.i, b.i)
  Protected *s.StackT = *ss - SizeOf(StackT)
  If *s\move : HUpd(@*s\ch\w[i], b, 16384) : EndIf
  *s - SizeOf(StackT)
  If *s\move : HUpd(@*s\ch\w[i], b, 16384) : EndIf
  *s - (2 * SizeOf(StackT))
  If *s\move : HUpd(@*s\ch\w[i], b / 2, 16384) : EndIf
EndProcedure

Procedure UpdQuiet(*t.ThreadT, *p.PosT, *ss.StackT, m.i, b.i)
  HUpd(@*t\hist[HIdx(*p, m)], b, 16384)
  UpdCont(*ss, (*p\b[m & 63] * 64) + ((m >> 6) & 63), b)
EndProcedure

Macro IsNoisy(_m)
  ((_m) & $C000)                                     ; capture or promotion
EndMacro

#ST_TT = 0 : #ST_GENC = 1 : #ST_CAP = 2 : #ST_KILL = 3 : #ST_GENQ = 4 : #ST_QUIET = 5 : #ST_BAD = 6 : #ST_END = 7

Procedure.i PickBest(*ss.StackT)
  Protected i, b = *ss\cur, bs = *ss\l[b]\s, m
  For i = b + 1 To *ss\n - 1
    If *ss\l[i]\s > bs : bs = *ss\l[i]\s : b = i : EndIf
  Next
  m = *ss\l[b]\m
  *ss\l[b]\m = *ss\l[*ss\cur]\m : *ss\l[b]\s = *ss\l[*ss\cur]\s
  *ss\l[*ss\cur]\m = m : *ss\l[*ss\cur]\s = bs
  *ss\cur + 1
  ProcedureReturn m
EndProcedure

; qs: 0 = main search, 1 = captures only, 2 = evasions
Procedure.i NextMove(*t.ThreadT, *p.PosT, *ss.StackT, skipQ.i, qs.i)
  Protected m, i, c, pc, s, thr.q, us, th, to_
  Repeat
    Select *ss\stage
      Case #ST_TT
        *ss\stage = #ST_GENC
        If *ss\ttm : ProcedureReturn *ss\ttm : EndIf
      Case #ST_GENC
        *ss\n = GenMoves(*p, @*ss\l[0], 0, #GEN_NOISY) : *ss\cur = 0 : *ss\nbad = 0
        For i = 0 To *ss\n - 1
          m = *ss\l[i]\m
          c = CapIdx(*p, m)
          s = *t\cap[c] + (PVal(*p\b[(m >> 6) & 63]) * 16)
          If m >> 12 = #F_EP : s + 1600 : EndIf
          If m & $8000 : If (m >> 12) & 3 = 3 : s + 15000 : Else : s - 30000 : EndIf : EndIf
          *ss\l[i]\s = s
        Next
        *ss\stage = #ST_CAP
      Case #ST_CAP
        If *ss\cur < *ss\n
          m = PickBest(*ss)
          If m = *ss\ttm : Continue : EndIf
          If qs : ProcedureReturn m : EndIf
          If See(*p, m, -*ss\l[*ss\cur - 1]\s / 48) = 0
            If *ss\nbad < 64 : *ss\bad[*ss\nbad] = m : *ss\nbad + 1 : EndIf
            Continue
          EndIf
          ProcedureReturn m
        EndIf
        If qs = 1 : ProcedureReturn 0 : EndIf
        *ss\stage = #ST_KILL
      Case #ST_KILL
        *ss\stage = #ST_GENQ
        If skipQ = 0 And *ss\killer And *ss\killer <> *ss\ttm And IsLegal(*p, *ss\killer) : ProcedureReturn *ss\killer : EndIf
      Case #ST_GENQ
        *ss\stage = #ST_QUIET
        *ss\n = 0 : *ss\cur = 0
        If skipQ = 0
          *ss\n = GenMoves(*p, @*ss\l[0], 0, #GEN_QUIET)
          us = *p\stm
          thr = PawnAtts(*p\t[#P] & *p\c[us ! 1], us ! 1)
          Protected *s1.StackT = *ss - SizeOf(StackT), *s2.StackT = *s1 - SizeOf(StackT), *s4.StackT = *s2 - (2 * SizeOf(StackT))
          For i = 0 To *ss\n - 1
            m = *ss\l[i]\m : to_ = (m >> 6) & 63
            pc = *p\b[m & 63] : c = (pc * 64) + to_
            s = *t\hist[HIdx(*p, m)] + *s1\ch\w[c] + *s2\ch\w[c] + (*s4\ch\w[c] / 2)
            pc = pc - (us * 6)
            If pc <> #P And pc <> #K
              If thr & (1 << (m & 63)) : s + 6000 + (pc * 1500) : EndIf
              If thr & (1 << to_) : s - 6000 - (pc * 1500) : EndIf
            EndIf
            *ss\l[i]\s = s
          Next
        EndIf
      Case #ST_QUIET
        If skipQ = 0 And *ss\cur < *ss\n
          m = PickBest(*ss)
          If m = *ss\ttm Or (m = *ss\killer And qs = 0) : Continue : EndIf
          If m = *ss\killer : Continue : EndIf
          ProcedureReturn m
        EndIf
        *ss\stage = #ST_BAD : *ss\cur = 0
      Case #ST_BAD
        If *ss\cur < *ss\nbad : *ss\cur + 1 : ProcedureReturn *ss\bad[*ss\cur - 1] : EndIf
        ProcedureReturn 0
    EndSelect
  ForEver
EndProcedure

; --------------------------------------------------------------- search helpers
Procedure DoMove(*t.ThreadT, *ss.StackT, ply.i, m.i)
  Protected *p.PosT = @*t\pos[ply]
  *ss\move = m
  *ss\ch = @*t\cont[((*p\b[m & 63] * 64) + ((m >> 6) & 63)) * 768]
  MakeMove(*p, @*t\pos[ply + 1], m)
  Prefetch(*t, *t\pos[ply + 1]\key)
  *t\ok[(ply * 2) + 2] = 0 : *t\ok[(ply * 2) + 3] = 0
  *t\keys[*t\base + ply + 1] = *t\pos[ply + 1]\key
  *t\nodes + 1
EndProcedure

Procedure.i IsDraw(*t.ThreadT, ply.i)
  Protected *p.PosT = @*t\pos[ply], i, k = *t\base + ply, cnt, lim
  If *p\fifty >= 100
    If *p\checkers = 0 : ProcedureReturn 1 : EndIf
    ProcedureReturn Bool(GenMoves(*p, @*t\ss[ply + #SSO]\l[0], 0, #GEN_ALL) > 0)
  EndIf
  lim = IMin(*p\fifty, k)
  For i = 4 To lim Step 2
    If *t\keys[k - i] = *p\key
      If i < ply : ProcedureReturn 1 : EndIf
      cnt + 1
      If cnt = 2 : ProcedureReturn 1 : EndIf
    EndIf
  Next
  ProcedureReturn InsufficientMaterial(*p)
EndProcedure

Procedure.i CheckStop(*t.ThreadT)
  If StopFlag And *t\silent = 0 : ProcedureReturn 1 : EndIf
  If *t\nodeLimit And *t\nodes >= *t\nodeLimit
    If *t\silent = 0 : StopFlag = 1 : EndIf
    ProcedureReturn 1
  EndIf
  If *t\id = 0 And *t\silent = 0 And (*t\nodes & 1023) = 0 And HardT And Pondering = 0
    If NowMs() - StartT >= HardT : StopFlag = 1 : ProcedureReturn 1 : EndIf
  EndIf
  ProcedureReturn 0
EndProcedure

Procedure.i ScoreFromTT(s.i, ply.i)
  If s >= #MATEIN : ProcedureReturn s - ply : EndIf
  If s <= -#MATEIN : ProcedureReturn s + ply : EndIf
  ProcedureReturn s
EndProcedure

Procedure.i ContCorrIdx(*ss.StackT, *p.PosT)
  Protected *s1.StackT = *ss - SizeOf(StackT), *s2.StackT = *s1 - SizeOf(StackT)
  If *s1\move = 0 Or *s2\move = 0 : ProcedureReturn 0 : EndIf
  ; previous move's destination holds its piece; the one before is reduced to type+square
  ProcedureReturn (((*p\b[(*s1\move >> 6) & 63] % 12) * 64) + ((*s1\move >> 6) & 63)) * 768 + (((*p\b[(*s2\move >> 6) & 63] % 12) * 64) + ((*s2\move >> 6) & 63))
EndProcedure

Procedure.i Corrected(*t.ThreadT, *p.PosT, *ss.StackT, ev.i)
  Protected c = *p\stm * 16384, v
  v = (*t\pcorr[c + (*p\pawnKey & 16383)] * 2) + *t\ncorr[c + (*p\npKey[0] & 16383)] + *t\ncorr[c + 32768 + (*p\npKey[1] & 16383)]
  v = v + *t\ccorr[ContCorrIdx(*ss, *p)]
  ProcedureReturn Clamp(ev + (v / 40), -30000, 30000)
EndProcedure

Procedure UpdCorr(*t.ThreadT, *p.PosT, *ss.StackT, diff.i, depth.i)
  Protected c = *p\stm * 16384, b = Clamp(diff * depth / 8, -256, 256)
  HUpd(@*t\pcorr[c + (*p\pawnKey & 16383)], b, 1024)
  HUpd(@*t\ncorr[c + (*p\npKey[0] & 16383)], b, 1024)
  HUpd(@*t\ncorr[c + 32768 + (*p\npKey[1] & 16383)], b, 1024)
  c = ContCorrIdx(*ss, *p)
  If c : HUpd(@*t\ccorr[c], b, 1024) : EndIf
EndProcedure

; --------------------------------------------------------------- quiescence
Procedure.i QSearch(*t.ThreadT, alpha.i, beta.i, ply.i)
  Protected *p.PosT = @*t\pos[ply], *ss.StackT = @*t\ss[ply + #SSO], d.TTData, hit, ttv = #NONE, best, raw = #NONE, fut, m, v, bm, a0 = alpha, chk = Bool(*p\checkers <> 0), mc, qs, pv = Bool(beta - alpha > 1)
  If CheckStop(*t) Or IsDraw(*t, ply) : ProcedureReturn 0 : EndIf
  If ply > *t\sel : *t\sel = ply : EndIf
  If ply >= #MAXPLY - 2
    If chk : ProcedureReturn 0 : EndIf
    ProcedureReturn Evaluate(*t, ply)
  EndIf
  hit = TTProbe(*t, *p\key, @d)
  If hit
    ttv = ScoreFromTT(d\p\score, ply)
    If pv = 0
      If (d\p\flags & #B_LOWER And ttv >= beta) Or (d\p\flags & #B_UPPER And ttv <= alpha) : ProcedureReturn ttv : EndIf
    EndIf
  EndIf
  If chk
    best = -#MATE + ply : fut = -#INF : *ss\ev = #NONE : qs = 2
  Else
    qs = 1
    If hit And d\p\eval <> #NONE : raw = d\p\eval : Else : raw = Evaluate(*t, ply) : EndIf
    best = Corrected(*t, *p, *ss, raw) : *ss\ev = best
    If hit And ((d\p\flags & #B_LOWER And ttv > best) Or (d\p\flags & #B_UPPER And ttv < best)) And ttv > -#MATEIN And ttv < #MATEIN : best = ttv : EndIf
    If best >= beta
      If hit = 0 : TTStore(*t, *p\key, 0, best, raw, 0, #B_LOWER, 0, ply) : EndIf
      ProcedureReturn best
    EndIf
    If best > alpha : alpha = best : EndIf
    fut = best + 130
  EndIf
  *ss\stage = #ST_TT : *ss\ttm = 0 : *ss\killer = 0 : *ss\nbad = 0
  If hit And d\p\move And (chk Or IsNoisy(d\p\move)) And IsLegal(*p, d\p\move) : *ss\ttm = d\p\move : EndIf
  Repeat
    m = NextMove(*t, *p, *ss, 0, qs)
    If m = 0 : Break : EndIf
    mc + 1
    If best > -#MATEIN
      If chk = 0
        If m & $8000 = 0
          If fut <= alpha And See(*p, m, 1) = 0 : best = IMax(best, fut) : Continue : EndIf
          If fut + PVal(*p\b[(m >> 6) & 63]) <= alpha And m >> 12 <> #F_EP : best = IMax(best, fut + PVal(*p\b[(m >> 6) & 63])) : Continue : EndIf
        EndIf
        If See(*p, m, -20) = 0 : Continue : EndIf
      Else
        If IsNoisy(m) = 0 : Break : EndIf            ; one good evasion found, skip the quiet ones
      EndIf
    EndIf
    DoMove(*t, *ss, ply, m)
    v = -QSearch(*t, -beta, -alpha, ply + 1)
    If CheckStop(*t) : ProcedureReturn 0 : EndIf
    If v > best
      best = v
      If v > alpha
        bm = m : alpha = v
        If v >= beta : Break : EndIf
      EndIf
    EndIf
  ForEver
  If best >= beta : v = #B_LOWER : Else : v = #B_UPPER : EndIf
  TTStore(*t, *p\key, bm, best, raw, 0, v, 0, ply)
  ProcedureReturn best
EndProcedure

; --------------------------------------------------------------- main search
Procedure.i Search(*t.ThreadT, alpha.i, beta.i, depth.i, ply.i, cut.i)
  Protected *p.PosT = @*t\pos[ply], *ss.StackT = @*t\ss[ply + #SSO], *s1.StackT = *ss - SizeOf(StackT), *s2.StackT = *s1 - SizeOf(StackT), *n1.StackT = *ss + SizeOf(StackT)
  Protected pv = Bool(beta - alpha > 1), chk = Bool(*p\checkers <> 0), ex, d.TTData, hit, ttv = #NONE, ttm, ttpv, raw = #NONE, ev, est, imp, best = -#INF, bm, a0 = alpha
  Protected m, v, r, nd, ext, mc, nq, nc, quiet, h, skipQ, nonpawn, i, sb, ld, b, ri = -1, n0.q, pb, ttnoisy, opw, gchk
  If depth <= 0 : ProcedureReturn QSearch(*t, alpha, beta, ply) : EndIf
  If depth >= #MAXPLY : depth = #MAXPLY - 1 : EndIf
  ex = *ss\excl
  *t\pvn[ply] = 0
  If CheckStop(*t) : ProcedureReturn 0 : EndIf
  If ply
    If ply > *t\sel : *t\sel = ply : EndIf
    If IsDraw(*t, ply) : ProcedureReturn 0 : EndIf
    If ply >= #MAXPLY - 2
      If chk : ProcedureReturn 0 : EndIf
      ProcedureReturn Evaluate(*t, ply)
    EndIf
    alpha = IMax(alpha, -#MATE + ply) : beta = IMin(beta, #MATE - ply - 1)
    If alpha >= beta : ProcedureReturn alpha : EndIf
    a0 = alpha
  EndIf
  If ex = 0
    hit = TTProbe(*t, *p\key, @d)
    If hit
      ttv = ScoreFromTT(d\p\score, ply)
      If d\p\move And IsLegal(*p, d\p\move) : ttm = d\p\move : EndIf
    EndIf
    If ply = 0 And *t\rootDepth > 1 : ttm = *t\rm[*t\pvIdx]\m : EndIf
    ttpv = pv | ((d\p\flags >> 2) & 1)
    ttnoisy = Bool(IsNoisy(ttm))
    If pv = 0 And hit And d\p\depth >= depth And *p\fifty < 90
      If (d\p\flags & #B_LOWER And ttv >= beta) Or (d\p\flags & #B_UPPER And ttv <= alpha)
        If ttm And ttnoisy = 0 And ttv >= beta : UpdQuiet(*t, *p, *ss, ttm, IMin(120 * depth, 1200)) : EndIf
        ProcedureReturn ttv
      EndIf
    EndIf
  EndIf
  *n1\excl = 0 : *n1\killer = 0 : *n1\cutoffs = 0
  nonpawn = Bool(*p\c[*p\stm] & ~(*p\t[#P] | *p\t[#K]))
  ; static evaluation
  If chk
    ev = #NONE : est = #NONE : *ss\ev = #NONE
  Else
    If ex
      ev = *ss\ev : est = ev
    Else
      If hit And d\p\eval <> #NONE : raw = d\p\eval : Else
        raw = Evaluate(*t, ply)
        If hit = 0 : TTStore(*t, *p\key, 0, -#INF, raw, -2, 0, ttpv, 0) : EndIf
      EndIf
      ev = Corrected(*t, *p, *ss, raw) : *ss\ev = ev : est = ev
      If hit And ((d\p\flags & #B_LOWER And ttv > ev) Or (d\p\flags & #B_UPPER And ttv < ev)) : est = ttv : EndIf
    EndIf
    If *s2\ev <> #NONE : imp = Bool(ev > *s2\ev)
    Else
      *s2 = *s2 - (2 * SizeOf(StackT))
      If *s2\ev <> #NONE : imp = Bool(ev > *s2\ev) : Else : imp = 1 : EndIf
    EndIf
    opw = Bool(*s1\ev <> #NONE And ev > -*s1\ev)      ; opponent's last move made things worse for them
  EndIf
  ; node level pruning (off for "go mate": it hides quiet sacrifices)
  If pv = 0 And chk = 0 And ex = 0 And Lim\mate = 0
    If depth <= 9 And est < #MATEIN And beta > -#MATEIN And est - (60 * (depth - imp)) - (20 * (1 - opw)) + 10 >= beta And (ttm = 0 Or ttnoisy)
      ProcedureReturn beta + ((est - beta) / 3)
    EndIf
    If depth <= 4 And est + 220 + (230 * depth * depth) <= alpha And alpha < #MATEIN
      v = QSearch(*t, alpha, alpha + 1, ply)
      If v <= alpha : ProcedureReturn v : EndIf
    EndIf
    If cut And depth >= 3 And *s1\move And est >= beta And ev >= beta - (18 * depth) + 130 And nonpawn And beta > -#MATEIN And ply >= *t\nmpMin
      r = 4 + (depth / 3) + IMin((est - beta) / 200, 3)
      *ss\move = 0 : *ss\ch = @*t\cont[768 * 768]
      MakeNull(*p, @*t\pos[ply + 1])
      *t\ok[(ply * 2) + 2] = 0 : *t\ok[(ply * 2) + 3] = 0
      *t\keys[*t\base + ply + 1] = *t\pos[ply + 1]\key
      Prefetch(*t, *t\pos[ply + 1]\key)
      *t\nodes + 1
      v = -Search(*t, -beta, -beta + 1, depth - r, ply + 1, 0)
      If CheckStop(*t) : ProcedureReturn 0 : EndIf
      If v >= beta
        If v >= #MATEIN : v = beta : EndIf
        If depth < 15 Or *t\nmpMin : ProcedureReturn v : EndIf
        *t\nmpMin = ply + ((depth - r) * 3 / 4)
        sb = Search(*t, beta - 1, beta, depth - r, ply, 0)
        *t\nmpMin = 0
        If sb >= beta : ProcedureReturn v : EndIf
      EndIf
    EndIf
    pb = beta + 190 - (imp * 50)
    If depth >= 5 And beta < #MATEIN And beta > -#MATEIN And (hit = 0 Or d\p\depth < depth - 3 Or ttv >= pb)
      *ss\stage = #ST_TT : *ss\ttm = 0 : *ss\nbad = 0
      If ttnoisy : *ss\ttm = ttm : EndIf
      Repeat
        m = NextMove(*t, *p, *ss, 1, 1)
        If m = 0 : Break : EndIf
        If See(*p, m, pb - ev) = 0 : Continue : EndIf
        DoMove(*t, *ss, ply, m)
        v = -QSearch(*t, -pb, -pb + 1, ply + 1)
        If v >= pb : v = -Search(*t, -pb, -pb + 1, depth - 4, ply + 1, cut ! 1) : EndIf
        If CheckStop(*t) : ProcedureReturn 0 : EndIf
        If v >= pb
          TTStore(*t, *p\key, m, v, raw, depth - 3, #B_LOWER, ttpv, ply)
          ProcedureReturn v
        EndIf
      ForEver
    EndIf
  EndIf
  If depth >= 4 And ttm = 0 And (pv Or cut) And ex = 0 : depth - 1 : EndIf

  *ss\stage = #ST_TT : *ss\ttm = ttm : *ss\nbad = 0
  If ex : *ss\ttm = 0 : EndIf
  Repeat
    m = NextMove(*t, *p, *ss, skipQ, 0)
    If m = 0 : Break : EndIf
    If m = ex : Continue : EndIf
    If ply = 0
      ri = -1
      For i = *t\pvIdx To *t\nrm - 1
        If *t\rm[i]\m = m : ri = i : Break : EndIf
      Next
      If ri < 0 : Continue : EndIf
      n0 = *t\nodes
    EndIf
    mc + 1
    quiet = Bool(IsNoisy(m) = 0)
    If quiet : h = QuietHist(*t, *p, *ss, m) : Else : h = *t\cap[CapIdx(*p, m)] * 2 : EndIf
    r = Lmr((IMin(depth, 63) * 64) + IMin(mc, 63))
    ; move level pruning
    If ply And best > -#MATEIN And nonpawn And Lim\mate = 0
      ld = IMax(depth - 1 - ((r - (h / 10)) / 1024), 0)
      If quiet
        If skipQ = 0 And mc >= (4 + (depth * depth)) / (2 - imp) : skipQ = 1 : EndIf
        If chk = 0 And ld <= 8 And ev + 60 + (75 * ld) <= alpha
          If best < ev + 60 + (75 * ld) And best > -#MATEIN And alpha < #MATEIN : best = IMax(best, IMin(alpha, ev + 60 + (75 * ld))) : EndIf
          skipQ = 1 : Continue
        EndIf
        If ld <= 5 And h < -4500 * depth : Continue : EndIf
        If See(*p, m, -24 * ld * ld) = 0 : Continue : EndIf
      Else
        If See(*p, m, -95 * depth - (h / 64)) = 0 : Continue : EndIf
      EndIf
    EndIf
    ; extensions
    ext = 0
    If ply And m = ttm And ex = 0 And depth >= 5 And d\p\depth >= depth - 3 And d\p\flags & #B_LOWER And ttv < #MATEIN And ttv > -#MATEIN And ply < *t\rootDepth * 2
      sb = ttv - (depth * (1 + Bool(ttpv And pv = 0)))
      *ss\excl = m
      v = Search(*t, sb - 1, sb, (depth - 1) / 2, ply, cut)
      *ss\excl = 0
      If CheckStop(*t) : ProcedureReturn 0 : EndIf
      If v < sb
        ext = 1
        If pv = 0 And v < sb - 15 : ext = 2 : If quiet And v < sb - 90 : ext = 3 : EndIf : EndIf
      ElseIf v >= beta And v < #MATEIN And v > -#MATEIN
        ProcedureReturn v                            ; multi-cut
      ElseIf ttv >= beta
        ext = -3
      ElseIf cut
        ext = -2
      EndIf
      *ss\stage = #ST_GENC : *ss\ttm = ttm : *ss\nbad = 0
      *n1\cutoffs = 0
    EndIf
    DoMove(*t, *ss, ply, m)
    gchk = Bool(*t\pos[ply + 1]\checkers <> 0)
    nd = depth - 1 + ext
    If depth >= 2 And mc > 1 + Bool(ply = 0) And Lim\mate = 0
      If quiet = 0 : r = r * 2 / 3 : EndIf
      r + ((1 - imp) * 700)
      If cut : r + 1700 : EndIf
      If ttpv : r - 900 : If pv : r - 700 : EndIf : EndIf
      If ttnoisy And quiet : r + 700 : EndIf
      If gchk : r - 800 : EndIf
      If m = *ss\killer : r - 900 : EndIf
      If *n1\cutoffs > 3 : r + 700 : EndIf
      r - (h / 6)
      b = Clamp(nd - (r / 1024), 1, nd + Bool(pv))
      v = -Search(*t, -alpha - 1, -alpha, b, ply + 1, 1)
      If v > alpha And b < nd
        If v > best + 45 + (2 * nd) : nd + 1 : ElseIf v < best + 8 : nd - 1 : EndIf
        If b < nd : v = -Search(*t, -alpha - 1, -alpha, nd, ply + 1, cut ! 1) : EndIf
        If quiet : UpdCont(*ss, (*p\b[m & 63] * 64) + ((m >> 6) & 63), IMin(150 * depth, 1500) * (Bool(v > alpha) * 2 - 1)) : EndIf
      EndIf
    ElseIf pv = 0 Or mc > 1
      v = -Search(*t, -alpha - 1, -alpha, nd, ply + 1, cut ! 1)
    EndIf
    If pv And (mc = 1 Or v > alpha)
      v = -Search(*t, -beta, -alpha, nd, ply + 1, 0)
    EndIf
    If CheckStop(*t) : ProcedureReturn 0 : EndIf
    If ply = 0
      *t\rm[ri]\nodes + *t\nodes - n0
      If mc = 1 Or v > alpha
        *t\rm[ri]\score = v : *t\rm[ri]\sel = *t\sel
        *t\rm[ri]\pv[0] = m : *t\rm[ri]\pvn = 1 + *t\pvn[1]
        For i = 0 To *t\pvn[1] - 1 : *t\rm[ri]\pv[i + 1] = *t\pv[(#MAXPLY + 8) + i] : Next
      Else
        *t\rm[ri]\score = -#INF
      EndIf
    EndIf
    If v > best
      best = v
      If v > alpha
        bm = m
        If pv And ply
          *t\pv[ply * (#MAXPLY + 8)] = m
          *t\pvn[ply] = IMin(1 + *t\pvn[ply + 1], #MAXPLY - ply)
          CopyMemory(@*t\pv[(ply + 1) * (#MAXPLY + 8)], @*t\pv[(ply * (#MAXPLY + 8)) + 1], (*t\pvn[ply] - 1) * 4)
        EndIf
        If v >= beta : *ss\cutoffs + 1 : Break : EndIf
        alpha = v
        If depth > 3 And depth < 13 And v < #MATEIN And v > -#MATEIN : depth - 1 : EndIf
      EndIf
    EndIf
    If m <> bm
      If quiet : If nq < 64 : *ss\tq[nq] = m : nq + 1 : EndIf
      ElseIf nc < 32 : *ss\tc[nc] = m : nc + 1 : EndIf
    EndIf
  ForEver
  If mc = 0
    If ex : ProcedureReturn alpha : EndIf
    If chk : ProcedureReturn -#MATE + ply : EndIf
    ProcedureReturn 0
  EndIf
  If best = -#INF : best = alpha : EndIf
  If bm And best >= beta
    b = IMin((170 * depth) - 60, 1900) : v = IMin((190 * depth) - 60, 1700)
    If IsNoisy(bm) = 0
      *ss\killer = bm
      If depth > 3 Or nq > 0 : UpdQuiet(*t, *p, *ss, bm, b) : EndIf
      For i = 0 To nq - 1 : UpdQuiet(*t, *p, *ss, *ss\tq[i], -v) : Next
    Else
      HUpd(@*t\cap[CapIdx(*p, bm)], b, 16384)
    EndIf
    For i = 0 To nc - 1 : HUpd(@*t\cap[CapIdx(*p, *ss\tc[i])], -v, 16384) : Next
    If best < #MATEIN And best > -#MATEIN And ply : best = ((best * depth) + beta) / (depth + 1) : EndIf
  ElseIf bm = 0 And ply And *s1\move And IsNoisy(*s1\move) = 0
    ; the reply list failed: the opponent's quiet move was good
    HUpd(@*t\hist[HIdx(@*t\pos[ply - 1], *s1\move)], IMin(100 * depth, 1000), 16384)
  EndIf
  If ex = 0
    If ply Or *t\pvIdx = 0
      If best >= beta : b = #B_LOWER : ElseIf best > a0 And pv : b = #B_EXACT : Else : b = #B_UPPER : EndIf
      TTStore(*t, *p\key, bm, best, raw, depth, b, ttpv, ply)
    EndIf
    If chk = 0 And (bm = 0 Or IsNoisy(bm) = 0) And Not (best >= beta And best <= ev) And Not (bm = 0 And best >= ev) And best < #MATEIN And best > -#MATEIN
      UpdCorr(*t, *p, *ss, best - ev, depth)
    EndIf
  EndIf
  ProcedureReturn best
EndProcedure

; --------------------------------------------------------------- iterative deepening
Procedure.s ScoreStr(s.i)
  If s >= #MATEIN : ProcedureReturn "mate " + Str((#MATE - s + 1) / 2) : EndIf
  If s <= -#MATEIN : ProcedureReturn "mate " + Str(-(#MATE + s) / 2) : EndIf
  ProcedureReturn "cp " + Str(s * 100 / 200)
EndProcedure

Procedure.q TotalNodes()
  Protected i, n.q, *t.ThreadT
  For i = 0 To OptThreads - 1 : *t = Th(i) : n + *t\nodes : Next
  ProcedureReturn n
EndProcedure

Procedure.s PvStr(*t.ThreadT, i.i)
  Protected *p.PosT = AllocateMemory(SizeOf(PosT) * 2), k, s.s, *q.PosT = *p + SizeOf(PosT)
  CopyPos(*p, @*t\pos[0])
  For k = 0 To *t\rm[i]\pvn - 1
    If IsLegal(*p, *t\rm[i]\pv[k]) = 0 : Break : EndIf
    s + " " + MoveStr(*p, *t\rm[i]\pv[k])
    MakeMove(*p, *q, *t\rm[i]\pv[k]) : Swap *p, *q
  Next
  If *p > *q : *p = *q : EndIf
  FreeMemory(*p)
  ProcedureReturn s
EndProcedure

Procedure.i HashFull()
  Protected i, j, n, *c.TTCluster, d.TTData
  For i = 0 To 249
    *c = *TT + (i * 64)
    For j = 0 To 3
      d\d = *c\e[j]\dat
      If d\d And d\p\flags >> 3 = TTGen : n + 1 : EndIf
    Next
  Next
  ProcedureReturn n
EndProcedure

Procedure PrintInfo(*t.ThreadT, depth.i, idx.i, score.i, bound.s)
  Protected ms.q = NowMs() - StartT, n.q = TotalNodes(), s.s, w.d, l.d
  s = "info depth " + Str(depth) + " seldepth " + Str(*t\rm[idx]\sel) + " multipv " + Str(idx + 1) + " score " + ScoreStr(score) + bound
  If OptWDL
    w = 1 / (1 + Exp((190 - score) / 110.0)) : l = 1 / (1 + Exp((190 + score) / 110.0))
    s + " wdl " + Str(Int(w * 1000)) + " " + Str(1000 - Int(w * 1000) - Int(l * 1000)) + " " + Str(Int(l * 1000))
  EndIf
  s + " nodes " + Str(n) + " nps " + Str(n * 1000 / IMax(ms, 1)) + " hashfull " + Str(HashFull()) + " tbhits 0 time " + Str(ms)
  Out(s + " pv" + PvStr(*t, idx))
EndProcedure

Procedure SortRoot(*t.ThreadT, from.i)
  Protected i, j, r.RootMove
  For i = from + 1 To *t\nrm - 1                     ; stable insertion sort
    j = i
    If *t\rm[j]\score > *t\rm[j - 1]\score
      CopyMemory(@*t\rm[i], @r, SizeOf(RootMove))
      While j > from
        If *t\rm[j - 1]\score >= r\score : Break : EndIf
        CopyMemory(@*t\rm[j - 1], @*t\rm[j], SizeOf(RootMove))
        j - 1
      Wend
      CopyMemory(@r, @*t\rm[j], SizeOf(RootMove))
    EndIf
  Next
EndProcedure

Procedure Iterate(*t.ThreadT)
  Protected d, a, b, delta, v, i, stable, lastBest, mpv, prevScore, f.d, maxd = #MAXPLY - 8, fh, el.q, avg
  *t\nodes = 0 : *t\doneDepth = 0 : *t\nmpMin = 0 : *t\sel = 0
  For i = 0 To #SSO + #MAXPLY + 7
    *t\ss[i]\move = 0 : *t\ss[i]\ev = #NONE : *t\ss[i]\excl = 0 : *t\ss[i]\killer = 0 : *t\ss[i]\cutoffs = 0
    *t\ss[i]\ch = @*t\cont[768 * 768]
  Next
  *t\ok[0] = 0 : *t\ok[1] = 0
  *t\keys[*t\base] = *t\pos[0]\key
  If *t\silent = 0
    If Lim\depth : maxd = IMin(maxd, Lim\depth) : EndIf
    mpv = IMin(OptMultiPV, *t\nrm)
  Else
    mpv = 1
  EndIf
  avg = #NONE
  For d = 1 To maxd
    *t\rootDepth = d
    For i = 0 To *t\nrm - 1 : *t\rm[i]\prev = *t\rm[i]\score : Next
    For i = 0 To mpv - 1
      *t\pvIdx = i : *t\sel = 0
      delta = 14 : a = -#INF : b = #INF : fh = 0
      If d >= 5
        delta = 12 + (*t\rm[i]\prev * *t\rm[i]\prev / 14000)
        If delta > 500 : delta = 500 : EndIf
        a = IMax(*t\rm[i]\prev - delta, -#INF) : b = IMin(*t\rm[i]\prev + delta, #INF)
      EndIf
      Repeat
        v = Search(*t, a, b, IMax(d - fh, 1), 0, 0)
        SortRoot(*t, i)
        If CheckStop(*t) : Break 3 : EndIf
        If v <= a
          b = (a + b) / 2 : a = IMax(v - delta, -#INF) : fh = 0
        ElseIf v >= b
          b = IMin(v + delta, #INF) : If fh < 3 : fh + 1 : EndIf
        Else
          Break
        EndIf
        If *t\id = 0 And *t\silent = 0 And mpv = 1 And NowMs() - StartT > 3000
          If v <= a + delta : PrintInfo(*t, d, i, v, " upperbound") : Else : PrintInfo(*t, d, i, v, " lowerbound") : EndIf
        EndIf
        delta + (delta / 2)
        If delta > 1500 : delta = 2 * #INF : a = -#INF : b = #INF : EndIf
      ForEver
    Next
    *t\doneDepth = d : *t\bestScore = *t\rm[0]\score
    If *t\silent
      If *t\softNodes And *t\nodes >= *t\softNodes : Break : EndIf
      Continue
    EndIf
    If *t\id : Continue : EndIf
    For i = 0 To mpv - 1 : PrintInfo(*t, d, i, *t\rm[i]\score, "") : Next
    If Lim\mate And *t\rm[0]\score >= #MATE - (Lim\mate * 2) : Break : EndIf
    ; time management
    If *t\rm[0]\m = lastBest : stable + 1 : Else : stable = 0 : lastBest = *t\rm[0]\m : EndIf
    If SoftT And Pondering = 0
      el = NowMs() - StartT
      f = 1.35 - (0.07 * IMin(stable, 9))
      f = f * (1.75 - (1.15 * *t\rm[0]\nodes / IMax(*t\nodes, 1)))
      If prevScore <> 0 Or d > 1 : f = f * (1 + (Clamp(prevScore - *t\rm[0]\score, -10, 40) * 0.012)) : EndIf
      If *t\nrm = 1 : f = f * 0.2 : EndIf
      If el >= SoftT * f : Break : EndIf
    EndIf
    If d = 1 : prevScore = *t\rm[0]\score : Else : prevScore = ((prevScore * 2) + *t\rm[0]\score) / 3 : EndIf
  Next
EndProcedure

Procedure.i RootMoves(*t.ThreadT, filter.s)
  Protected i, n = GenMoves(@*t\pos[0], @*t\ss[#SSO]\l[0], 0, #GEN_ALL), m
  *t\nrm = 0
  For i = 0 To n - 1
    m = *t\ss[#SSO]\l[i]\m
    If filter <> "" And FindString(filter, " " + MoveStr(@*t\pos[0], m) + " ") = 0 : Continue : EndIf
    *t\rm[*t\nrm]\m = m : *t\rm[*t\nrm]\score = -#INF : *t\rm[*t\nrm]\nodes = 0
    *t\rm[*t\nrm]\pvn = 1 : *t\rm[*t\nrm]\pv[0] = m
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
    If *t\pos[0]\checkers : Out("info depth 0 score mate 0") : Else : Out("info depth 0 score cp 0") : EndIf
  Else
    For i = 1 To OptThreads - 1 : ThH(i) = CreateThread(@Helper(), Th(i)) : Next
    Iterate(*t)
  EndIf
  While StopFlag = 0 And (Lim\infinite Or Pondering) : Delay(1) : Wend   ; the answer may only follow "stop"/"ponderhit"
  StopFlag = 1
  If *t\nrm = 0 : Out("bestmove 0000") : ProcedureReturn : EndIf
  For i = 1 To OptThreads - 1
    If ThH(i) : WaitThread(ThH(i)) : ThH(i) = 0 : EndIf
  Next
  If OptMultiPV = 1
    For i = 1 To OptThreads - 1
      *h = Th(i)
      If (*h\doneDepth > *b\doneDepth And *h\bestScore >= *b\bestScore) Or (*h\doneDepth >= *b\doneDepth And *h\bestScore > *b\bestScore + 20) : *b = *h : EndIf
    Next
    If *b <> *t : PrintInfo(*b, *b\doneDepth, 0, *b\bestScore, "") : EndIf
  EndIf
  s = "bestmove " + MoveStr(@*t\pos[0], *b\rm[0]\m)
  MakeMove(@*t\pos[0], @q, *b\rm[0]\m)
  If *b\rm[0]\pvn > 1 : m = *b\rm[0]\pv[1] : ElseIf TTProbe(*t, q\key, @d) : m = d\p\move : EndIf
  If m And IsLegal(@q, m) : s + " ponder " + MoveStr(@q, m) : EndIf
  Out(s)
EndProcedure

Procedure ClearThread(*t.ThreadT)
  FillMemory(@*t\hist[0], OffsetOf(ThreadT\keys) - OffsetOf(ThreadT\hist))
EndProcedure

Procedure.i NewThread(id.i)
  Protected *m = AllocateMemory(SizeOf(ThreadT) + 64), *t.ThreadT = (*m + 63) & ~63
  *t\id = id
  ProcedureReturn *t
EndProcedure

Procedure SetThreads(n.i)
  Protected i
  OptThreads = n
  For i = 0 To n - 1 : If Th(i) = 0 : Th(i) = NewThread(i) : EndIf : Next
EndProcedure

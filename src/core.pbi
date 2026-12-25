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
  typedef float v8f  __attribute__((vector_size(32),aligned(1),may_alias));
EndHeaderSection

Enumeration : #P : #N : #B : #R : #Q : #K : EndEnumeration   ; piece types; piece = colour*6 + type
#EMPTY = 12
#STARTFEN = "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1"

; move = from | to<<6 | flag<<12
#F_DOUBLE = 1 : #F_OO = 2 : #F_OOO = 3 : #F_CAP = 4 : #F_EP = 5 : #F_PROMO = 8   ; promo: 8..11 = N,B,R,Q ; +4 = capture

#FILE_A = $0101010101010101
#FILE_H = $8080808080808080
#RANK_1 = $FF
#RANK_3 = $FF0000
#RANK_6 = $FF0000000000
#RANK_8 = $FF00000000000000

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
  castleMask.a[64]      ; rights that survive a move touching this square
  crook.a[4]            ; rook start square for K,Q,k,q
  cempty.q[4]           ; squares that must be empty
  cking.q[4]            ; squares that must not be attacked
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
  ep.l                  ; -1 if none
  fifty.l
  ksq.l[2]
  nadd.l                ; dirty pieces for the network: piece*64+square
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

Global TB.TablesT
Global Chess960.i

Procedure.i Lsb(b.q)
  !return __builtin_ctzll(v_b);
EndProcedure
Procedure.i Popc(b.q)
  !return __builtin_popcountll(v_b);
EndProcedure
Procedure.q Shr(b.q, n.i)
  !return (quad)(((unsigned long long)v_b) >> v_n);
EndProcedure
Procedure.i Pext(b.q, m.q)
  !return __builtin_ia32_pext_di(v_b, v_m);
EndProcedure
Procedure.i MulHi(a.q, b.q)
  !return (integer)(((unsigned __int128)(unsigned long long)v_a * (unsigned long long)v_b) >> 64);
EndProcedure
Procedure CopyPos(*d.PosT, *s.PosT)
  !__builtin_memcpy(p_d, p_s, sizeof(*p_d));
EndProcedure

Procedure.i IMin(a.i, b.i)
  If a < b : ProcedureReturn a : EndIf
  ProcedureReturn b
EndProcedure
Procedure.i IMax(a.i, b.i)
  If a > b : ProcedureReturn a : EndIf
  ProcedureReturn b
EndProcedure
Procedure.i Clamp(v.i, lo.i, hi.i)
  If v < lo : ProcedureReturn lo : EndIf
  If v > hi : ProcedureReturn hi : EndIf
  ProcedureReturn v
EndProcedure

Procedure.q NextRnd(*s.Quad)
  Protected x.q = *s\q
  x = x ! (x << 13)
  x = x ! Shr(x, 7)
  x = x ! (x << 17)
  *s\q = x
  ProcedureReturn x * $2545F4914F6CDD1D
EndProcedure

Procedure.q RookAtt(sq.i, occ.q)
  ProcedureReturn TB\slid[TB\roff[sq] + Pext(occ, TB\rmask[sq])]
EndProcedure
Procedure.q BishopAtt(sq.i, occ.q)
  ProcedureReturn TB\slid[TB\boff[sq] + Pext(occ, TB\bmask[sq])]
EndProcedure

Procedure.q PieceAtt(type.i, sq.i, occ.q)      ; not for pawns
  Select type
    Case #N : ProcedureReturn TB\knight[sq]
    Case #B : ProcedureReturn BishopAtt(sq, occ)
    Case #R : ProcedureReturn RookAtt(sq, occ)
    Case #Q : ProcedureReturn BishopAtt(sq, occ) | RookAtt(sq, occ)
  EndSelect
  ProcedureReturn TB\king[sq]
EndProcedure

Procedure.q PawnAtts(bb.q, col.i)
  If col = 0
    ProcedureReturn ((bb & ~#FILE_A) << 7) | ((bb & ~#FILE_H) << 9)
  EndIf
  ProcedureReturn Shr(bb & ~#FILE_A, 9) | Shr(bb & ~#FILE_H, 7)
EndProcedure

Procedure.q SlowRay(sq.i, occ.q, diag.i, edges.i)   ; edges=0 leaves out the last square of each ray (mask)
  Protected d, df, dr, f, r, a.q
  For d = 0 To 3
    If diag
      df = 1 - ((d & 1) * 2) : dr = 1 - (d & 2)
    Else
      Select d
        Case 0 : df = 1 : dr = 0
        Case 1 : df = -1 : dr = 0
        Case 2 : df = 0 : dr = 1
        Case 3 : df = 0 : dr = -1
      EndSelect
    EndIf
    f = (sq & 7) + df : r = (sq >> 3) + dr
    While f >= 0 And f < 8 And r >= 0 And r < 8
      If edges = 0 And (f + df < 0 Or f + df > 7 Or r + dr < 0 Or r + dr > 7) : Break : EndIf
      a = a | (1 << ((r * 8) + f))
      If occ & (1 << ((r * 8) + f)) : Break : EndIf
      f + df : r + dr
    Wend
  Next
  ProcedureReturn a
EndProcedure

Procedure InitTables()
  Protected s, s2, i, f, r, f2, r2, off, sub.q, m.q, seed.q = 1070372631187
  For s = 0 To 63
    f = s & 7 : r = s >> 3
    For s2 = 0 To 63
      f2 = (s2 & 7) - f : r2 = (s2 >> 3) - r : If f2 < 0 : f2 = -f2 : EndIf : If r2 < 0 : r2 = -r2 : EndIf
      If (f2 = 1 And r2 = 2) Or (f2 = 2 And r2 = 1) : TB\knight[s] = TB\knight[s] | (1 << s2) : EndIf
      If s <> s2 And f2 <= 1 And r2 <= 1 : TB\king[s] = TB\king[s] | (1 << s2) : EndIf
    Next
    TB\pawn[s] = PawnAtts(1 << s, 0)
    TB\pawn[64 + s] = PawnAtts(1 << s, 1)
  Next
  For i = 0 To 1
    For s = 0 To 63
      m = SlowRay(s, 0, i, 0)
      If i : TB\bmask[s] = m : TB\boff[s] = off : Else : TB\rmask[s] = m : TB\roff[s] = off : EndIf
      sub = 0
      Repeat
        TB\slid[off + Pext(sub, m)] = SlowRay(s, sub, i, 1)
        sub = (sub - m) & m
      Until sub = 0
      off + (1 << Popc(m))
    Next
  Next
  For s = 0 To 63
    For s2 = 0 To 63
      If s <> s2
        If RookAtt(s, 0) & (1 << s2)
          TB\between[(s * 64) + s2] = RookAtt(s, 1 << s2) & RookAtt(s2, 1 << s)
          TB\line[(s * 64) + s2] = (RookAtt(s, 0) & RookAtt(s2, 0)) | (1 << s) | (1 << s2)
        ElseIf BishopAtt(s, 0) & (1 << s2)
          TB\between[(s * 64) + s2] = BishopAtt(s, 1 << s2) & BishopAtt(s2, 1 << s)
          TB\line[(s * 64) + s2] = (BishopAtt(s, 0) & BishopAtt(s2, 0)) | (1 << s) | (1 << s2)
        EndIf
      EndIf
    Next
  Next
  For i = 0 To 767 : TB\zob[i] = NextRnd(@seed) : Next
  For i = 1 To 15 : TB\zcastle[i] = NextRnd(@seed) : Next
  For i = 0 To 7
    m = NextRnd(@seed)
    For r = 0 To 7 : TB\zep[(r * 8) + i] = m : Next
  Next
  TB\zstm = NextRnd(@seed)
EndProcedure

Procedure.q AttackersTo(*p.PosT, sq.i, occ.q)       ; both colours
  ProcedureReturn (TB\pawn[sq] & *p\t[#P] & *p\c[1]) | (TB\pawn[64 + sq] & *p\t[#P] & *p\c[0]) | (TB\knight[sq] & *p\t[#N]) | (TB\king[sq] & *p\t[#K]) | (RookAtt(sq, occ) & (*p\t[#R] | *p\t[#Q])) | (BishopAtt(sq, occ) & (*p\t[#B] | *p\t[#Q]))
EndProcedure

; Works out checkers, pinned pieces and all squares attacked by the opponent
Procedure Finish(*p.PosT)
  Protected us = *p\stm, them = us ! 1, k = *p\ksq[us], occ.q = *p\c[0] | *p\c[1], th.q = *p\c[them], kb.q = 1 << k
  Protected o2.q = occ ! kb, bb.q, a.q, s, pin.q
  a = PawnAtts(*p\t[#P] & th, them) | TB\king[*p\ksq[them]]
  bb = *p\t[#N] & th
  While bb : a = a | TB\knight[Lsb(bb)] : bb & (bb - 1) : Wend
  bb = (*p\t[#B] | *p\t[#Q]) & th
  While bb : a = a | BishopAtt(Lsb(bb), o2) : bb & (bb - 1) : Wend
  bb = (*p\t[#R] | *p\t[#Q]) & th
  While bb : a = a | RookAtt(Lsb(bb), o2) : bb & (bb - 1) : Wend
  *p\threats = a
  If a & kb
    *p\checkers = AttackersTo(*p, k, occ) & th
  Else
    *p\checkers = 0
  EndIf
  bb = ((RookAtt(k, th) & (*p\t[#R] | *p\t[#Q])) | (BishopAtt(k, th) & (*p\t[#B] | *p\t[#Q]))) & th
  While bb
    s = Lsb(bb) : bb & (bb - 1)
    a = TB\between[(k * 64) + s] & occ
    If a And (a & (a - 1)) = 0 : pin = pin | a : EndIf
  Wend
  *p\pinned = pin
EndProcedure

Procedure TogglePiece(*p.PosT, pc.i, sq.i)
  Protected type = pc, col, z.q = TB\zob[(pc * 64) + sq], b.q = 1 << sq
  If pc >= 6 : type = pc - 6 : col = 1 : EndIf
  *p\t[type] = *p\t[type] ! b
  *p\c[col] = *p\c[col] ! b
  *p\key = *p\key ! z
  If type = #P : *p\pawnKey = *p\pawnKey ! z : Else : *p\npKey[col] = *p\npKey[col] ! z : EndIf
EndProcedure

Procedure MakeMove(*s.PosT, *p.PosT, m.i)            ; *p = *s after move m
  Protected from = m & 63, to_ = (m >> 6) & 63, fl = m >> 12, us, pc, cap, cs, rf, rt, npc, i
  CopyPos(*p, *s)
  us = *p\stm : pc = *p\b[from]
  *p\nadd = 1 : *p\nsub = 1
  *p\fifty + 1
  If *p\ep >= 0 : *p\key = *p\key ! TB\zep[*p\ep] : *p\ep = -1 : EndIf
  If fl = #F_OO Or fl = #F_OOO
    i = (us * 2) + fl - 2
    rf = TB\crook[i] : rt = (us * 56) + 5 - ((fl - 2) * 2)
    TogglePiece(*p, pc, from) : TogglePiece(*p, (us * 6) + #R, rf)
    *p\b[from] = #EMPTY : *p\b[rf] = #EMPTY
    TogglePiece(*p, pc, to_) : TogglePiece(*p, (us * 6) + #R, rt)
    *p\b[to_] = pc : *p\b[rt] = (us * 6) + #R
    *p\ksq[us] = to_
    *p\sub[0] = (pc * 64) + from : *p\add[0] = (pc * 64) + to_
    *p\sub[1] = (((us * 6) + #R) * 64) + rf : *p\add[1] = (((us * 6) + #R) * 64) + rt
    *p\nadd = 2 : *p\nsub = 2
  Else
    If fl & #F_CAP
      cs = to_
      If fl = #F_EP : cs = to_ ! 8 : EndIf
      cap = *p\b[cs]
      TogglePiece(*p, cap, cs)
      *p\b[cs] = #EMPTY
      *p\sub[1] = (cap * 64) + cs : *p\nsub = 2
      *p\fifty = 0
    EndIf
    npc = pc
    If fl & #F_PROMO : npc = (us * 6) + 1 + (fl & 3) : EndIf
    TogglePiece(*p, pc, from) : TogglePiece(*p, npc, to_)
    *p\b[from] = #EMPTY : *p\b[to_] = npc
    *p\sub[0] = (pc * 64) + from : *p\add[0] = (npc * 64) + to_
    If pc = us * 6
      *p\fifty = 0
      If fl = #F_DOUBLE
        i = from ! 24                                ; square behind the pawn (rank 2->3, 7->6)
        i = (from + to_) >> 1
        If TB\pawn[(us * 64) + i] & *p\t[#P] & *p\c[us ! 1]
          *p\ep = i : *p\key = *p\key ! TB\zep[i]
        EndIf
      EndIf
    ElseIf pc = (us * 6) + #K
      *p\ksq[us] = to_
    EndIf
  EndIf
  If *p\castle
    *p\key = *p\key ! TB\zcastle[*p\castle]
    *p\castle = *p\castle & TB\castleMask[from] & TB\castleMask[to_]
    *p\key = *p\key ! TB\zcastle[*p\castle]
  EndIf
  *p\stm = us ! 1
  *p\key = *p\key ! TB\zstm
  Finish(*p)
EndProcedure

Procedure MakeNull(*s.PosT, *p.PosT)
  CopyPos(*p, *s)
  If *p\ep >= 0 : *p\key = *p\key ! TB\zep[*p\ep] : *p\ep = -1 : EndIf
  *p\nadd = 0 : *p\nsub = 0
  *p\fifty + 1
  *p\stm = *p\stm ! 1
  *p\key = *p\key ! TB\zstm
  Finish(*p)
EndProcedure

Procedure.i EpLegal(*p.PosT, from.i)
  Protected us = *p\stm, k = *p\ksq[us], cs = *p\ep ! 8, th.q
  Protected occ.q = ((*p\c[0] | *p\c[1]) ! (1 << from) ! (1 << cs)) | (1 << *p\ep)
  th = *p\c[us ! 1] ! (1 << cs)
  ProcedureReturn Bool((AttackersTo(*p, k, occ) & th & ~(1 << cs)) = 0)
EndProcedure

Procedure.i CastleOk(*p.PosT, i.i)                   ; i = 0..3 for K,Q,k,q
  If (*p\castle & (1 << i)) = 0 Or *p\checkers : ProcedureReturn 0 : EndIf
  If (*p\c[0] | *p\c[1]) & TB\cempty[i] : ProcedureReturn 0 : EndIf
  If *p\threats & TB\cking[i] : ProcedureReturn 0 : EndIf
  If Chess960 And *p\pinned & (1 << TB\crook[i]) : ProcedureReturn 0 : EndIf
  ProcedureReturn 1
EndProcedure

Macro AddM(_from, _to, _fl)
  *l\i[n]\m = (_from) | ((_to) << 6) | ((_fl) << 12) : n + 1
EndMacro
Macro AddPromos(_from, _to, _c)
  AddM(_from, _to, 11 + _c) : AddM(_from, _to, 8 + _c) : AddM(_from, _to, 10 + _c) : AddM(_from, _to, 9 + _c)
EndMacro

#GEN_NOISY = 1 : #GEN_QUIET = 2 : #GEN_ALL = 3

; Generates strictly legal moves, returns the new count
Procedure.i GenMoves(*p.PosT, *l.MoveArr, n.i, mode.i)
  Protected us = *p\stm, them = us ! 1, k = *p\ksq[us], own.q = *p\c[us], opp.q = *p\c[them], occ.q = own | opp
  Protected chk.q = -1, tgt.q, bb.q, a.q, s, t, x.q, up, pawns.q, free.q, pinned.q = *p\pinned, prank.q, type
  ; king
  a = TB\king[k] & ~own & ~*p\threats
  If mode & #GEN_NOISY
    bb = a & opp
    While bb : t = Lsb(bb) : bb & (bb - 1) : AddM(k, t, #F_CAP) : Wend
  EndIf
  If mode & #GEN_QUIET
    bb = a & ~opp
    While bb : t = Lsb(bb) : bb & (bb - 1) : AddM(k, t, 0) : Wend
    If *p\castle And *p\checkers = 0
      If CastleOk(*p, us * 2) : AddM(k, (us * 56) + 6, #F_OO) : EndIf
      If CastleOk(*p, (us * 2) + 1) : AddM(k, (us * 56) + 2, #F_OOO) : EndIf
    EndIf
  EndIf
  If *p\checkers
    If *p\checkers & (*p\checkers - 1) : ProcedureReturn n : EndIf
    chk = *p\checkers | TB\between[(k * 64) + Lsb(*p\checkers)]
  EndIf
  tgt = 0
  If mode & #GEN_NOISY : tgt = opp : EndIf
  If mode & #GEN_QUIET : tgt = tgt | ~occ : EndIf
  tgt = tgt & chk
  ; pieces
  For type = #N To #Q
    bb = *p\t[type] & own
    If type = #N : bb = bb & ~pinned : EndIf
    While bb
      s = Lsb(bb) : bb & (bb - 1)
      a = PieceAtt(type, s, occ) & tgt
      If pinned & (1 << s) : a = a & TB\line[(k * 64) + s] : EndIf
      While a
        t = Lsb(a) : a & (a - 1)
        If opp & (1 << t) : AddM(s, t, #F_CAP) : Else : AddM(s, t, 0) : EndIf
      Wend
    Wend
  Next
  ; pawns
  pawns = *p\t[#P] & own
  up = 8 - (us * 16)
  prank = #RANK_8 : If us : prank = #RANK_1 : EndIf
  If mode & #GEN_NOISY
    bb = pawns
    While bb
      s = Lsb(bb) : bb & (bb - 1)
      a = TB\pawn[(us * 64) + s] & opp & chk
      If pinned & (1 << s) : a = a & TB\line[(k * 64) + s] : EndIf
      While a
        t = Lsb(a) : a & (a - 1)
        If prank & (1 << t) : AddPromos(s, t, 4) : Else : AddM(s, t, #F_CAP) : EndIf
      Wend
    Wend
    If *p\ep >= 0
      bb = TB\pawn[(them * 64) + *p\ep] & pawns
      While bb
        s = Lsb(bb) : bb & (bb - 1)
        If EpLegal(*p, s) : AddM(s, *p\ep, #F_EP) : EndIf
      Wend
    EndIf
  EndIf
  free = ~occ
  If us = 0 : x = (pawns << 8) & free : Else : x = Shr(pawns, 8) & free : EndIf
  If mode & #GEN_NOISY
    a = x & prank & chk
    While a
      t = Lsb(a) : a & (a - 1) : s = t - up
      If (pinned & (1 << s)) = 0 Or TB\line[(k * 64) + s] & (1 << t) : AddPromos(s, t, 0) : EndIf
    Wend
  EndIf
  If mode & #GEN_QUIET
    a = x & ~prank & chk
    While a
      t = Lsb(a) : a & (a - 1) : s = t - up
      If (pinned & (1 << s)) = 0 Or TB\line[(k * 64) + s] & (1 << t) : AddM(s, t, 0) : EndIf
    Wend
    If us = 0 : a = ((x & #RANK_3) << 8) & free & chk : Else : a = Shr(x & #RANK_6, 8) & free & chk : EndIf
    While a
      t = Lsb(a) : a & (a - 1) : s = t - (2 * up)
      If (pinned & (1 << s)) = 0 Or TB\line[(k * 64) + s] & (1 << t) : AddM(s, t, #F_DOUBLE) : EndIf
    Wend
  EndIf
  ProcedureReturn n
EndProcedure

; Full legality test for a move that may come from another position (hash move, killer)
Procedure.i IsLegal(*p.PosT, m.i)
  Protected from = m & 63, to_ = (m >> 6) & 63, fl = m >> 12, us = *p\stm, pc = *p\b[from], type, occ.q, tbit.q = 1 << to_, k = *p\ksq[us], up
  If m = 0 Or fl = 6 Or fl = 7 Or pc = #EMPTY Or (*p\c[us] & (1 << from)) = 0 : ProcedureReturn 0 : EndIf
  type = pc - (us * 6)
  If fl = #F_OO Or fl = #F_OOO
    If type <> #K Or to_ <> (us * 56) + 6 - ((fl - 2) * 4) : ProcedureReturn 0 : EndIf
    ProcedureReturn CastleOk(*p, (us * 2) + fl - 2)
  EndIf
  occ = *p\c[0] | *p\c[1]
  If fl = #F_EP
    If type <> #P Or *p\ep <> to_ Or (TB\pawn[(us * 64) + from] & tbit) = 0 : ProcedureReturn 0 : EndIf
    ProcedureReturn EpLegal(*p, from)
  EndIf
  If fl & #F_CAP
    If (*p\c[us ! 1] & tbit) = 0 : ProcedureReturn 0 : EndIf
  Else
    If occ & tbit : ProcedureReturn 0 : EndIf
  EndIf
  If type = #P
    If Bool(fl & #F_PROMO) <> Bool(tbit & (#RANK_1 | #RANK_8)) : ProcedureReturn 0 : EndIf
    up = 8 - (us * 16)
    If fl & #F_CAP
      If (TB\pawn[(us * 64) + from] & tbit) = 0 : ProcedureReturn 0 : EndIf
    ElseIf fl = #F_DOUBLE
      If to_ <> from + (2 * up) Or occ & (1 << (from + up)) Or (from >> 3) <> 1 + (us * 5) : ProcedureReturn 0 : EndIf
    Else
      If to_ <> from + up : ProcedureReturn 0 : EndIf
    EndIf
  Else
    If fl <> 0 And fl <> #F_CAP : ProcedureReturn 0 : EndIf
    If (PieceAtt(type, from, occ) & tbit) = 0 : ProcedureReturn 0 : EndIf
    If type = #K : ProcedureReturn Bool((*p\threats & tbit) = 0) : EndIf
  EndIf
  If *p\checkers
    If *p\checkers & (*p\checkers - 1) : ProcedureReturn 0 : EndIf
    If ((*p\checkers | TB\between[(k * 64) + Lsb(*p\checkers)]) & tbit) = 0 : ProcedureReturn 0 : EndIf
  EndIf
  If *p\pinned & (1 << from) And (TB\line[(k * 64) + from] & tbit) = 0 : ProcedureReturn 0 : EndIf
  ProcedureReturn 1
EndProcedure

Procedure.i InsufficientMaterial(*p.PosT)
  If *p\t[#P] | *p\t[#R] | *p\t[#Q] : ProcedureReturn 0 : EndIf
  ProcedureReturn Bool(Popc(*p\t[#N] | *p\t[#B]) <= 1)
EndProcedure

; ---------------------------------------------------------------- text I/O
Procedure.s SqName(s.i)
  ProcedureReturn Chr(97 + (s & 7)) + Chr(49 + (s >> 3))
EndProcedure

Procedure.s MoveStr(*p.PosT, m.i)
  Protected fl = m >> 12, t = (m >> 6) & 63, r.s
  If m = 0 : ProcedureReturn "0000" : EndIf
  If Chess960 And (fl = #F_OO Or fl = #F_OOO) : t = TB\crook[((t >> 5) & 2) + fl - 2] : EndIf
  r = SqName(m & 63) + SqName(t)
  If fl & #F_PROMO : r + Mid("nbrq", (fl & 3) + 1, 1) : EndIf
  ProcedureReturn r
EndProcedure

Procedure.i ParseMove(*p.PosT, s.s)
  Protected l.MoveItem, *l.MoveArr = AllocateMemory(256 * SizeOf(MoveItem)), n, i, r, t
  n = GenMoves(*p, *l, 0, #GEN_ALL)
  s = LCase(s)
  For i = 0 To n - 1
    If MoveStr(*p, *l\i[i]\m) = s : r = *l\i[i]\m : Break : EndIf
  Next
  If r = 0                                           ; accept both castling notations
    For i = 0 To n - 1
      t = *l\i[i]\m >> 12
      If t = #F_OO Or t = #F_OOO
        If s = SqName(*l\i[i]\m & 63) + SqName((*l\i[i]\m >> 6) & 63) Or s = SqName(*l\i[i]\m & 63) + SqName(TB\crook[(*p\stm * 2) + t - 2])
          r = *l\i[i]\m : Break
        EndIf
      EndIf
    Next
  EndIf
  FreeMemory(*l)
  ProcedureReturn r
EndProcedure

Procedure.q RangeMask(a.i, b.i)
  Protected i, m.q
  If a > b : Swap a, b : EndIf
  For i = a To b : m = m | (1 << i) : Next
  ProcedureReturn m
EndProcedure

Structure CastleT
  mask.a[64]
  rook.a[4]
  emp.q[4]
  kin.q[4]
EndStructure

Procedure.i SetFen(*p.PosT, fen.s)                   ; returns 0 when the position is unusable
  Protected i, f, r = 7, ch.s, pc, s.s, col, side, rs, kt, rt, n, ks, rights, ct.CastleT
  fen = Trim(ReplaceString(fen, "  ", " "))
  FillMemory(*p, SizeOf(PosT))
  For i = 0 To 63 : *p\b[i] = #EMPTY : Next
  s = StringField(fen, 1, " ")
  For i = 1 To Len(s)
    ch = Mid(s, i, 1)
    Select ch
      Case "/" : r - 1 : f = 0
      Case "1", "2", "3", "4", "5", "6", "7", "8" : f + Val(ch)
      Default
        pc = FindString("PNBRQKpnbrqk", ch) - 1
        If pc < 0 Or f > 7 Or r < 0 : ProcedureReturn 0 : EndIf
        *p\b[(r * 8) + f] = pc
        TogglePiece(*p, pc, (r * 8) + f)
        f + 1
    EndSelect
  Next
  If Popc(*p\t[#K] & *p\c[0]) <> 1 Or Popc(*p\t[#K] & *p\c[1]) <> 1 Or *p\t[#P] & (#RANK_1 | #RANK_8) : ProcedureReturn 0 : EndIf
  If Popc(*p\c[0]) > 16 Or Popc(*p\c[1]) > 16 : ProcedureReturn 0 : EndIf
  *p\ksq[0] = Lsb(*p\t[#K] & *p\c[0]) : *p\ksq[1] = Lsb(*p\t[#K] & *p\c[1])
  If StringField(fen, 2, " ") = "b" : *p\stm = 1 : *p\key = *p\key ! TB\zstm : EndIf
  ; castling (KQkq, or rook files for Chess960)
  ; built locally and only written when different: other threads may be playing games with the same tables
  For i = 0 To 63 : ct\mask[i] = 15 : Next
  s = StringField(fen, 3, " ")
  For i = 1 To Len(s)
    ch = Mid(s, i, 1)
    If ch = "-" : Break : EndIf
    col = Bool(LCase(ch) = ch) : ks = *p\ksq[col] : ch = UCase(ch) : rs = -1
    If ks >> 3 <> col * 7 : Continue : EndIf
    Select ch
      Case "K" : For n = ks + 1 To (col * 56) + 7 : If *p\b[n] = (col * 6) + #R : rs = n : EndIf : Next
      Case "Q" : For n = ks - 1 To col * 56 Step -1 : If *p\b[n] = (col * 6) + #R : rs = n : EndIf : Next
      Case "A", "B", "C", "D", "E", "F", "G", "H" : rs = (col * 56) + Asc(ch) - 65
    EndSelect
    If rs < 0 : Continue : EndIf
    If *p\b[rs] <> (col * 6) + #R : Continue : EndIf
    side = Bool(rs < ks) : n = (col * 2) + side
    kt = (col * 56) + 6 - (side * 4) : rt = (col * 56) + 5 - (side * 2)
    ct\rook[n] = rs
    ct\mask[rs] = ct\mask[rs] & ~(1 << n)
    ct\mask[ks] = ct\mask[ks] & ~(3 << (col * 2))
    ct\kin[n] = RangeMask(ks, kt)
    ct\emp[n] = (RangeMask(ks, kt) | RangeMask(rs, rt)) & ~(1 << ks) & ~(1 << rs)
    rights = rights | (1 << n)
  Next
  If rights
    For i = 0 To 63 : If TB\castleMask[i] <> ct\mask[i] : TB\castleMask[i] = ct\mask[i] : EndIf : Next
    For i = 0 To 3
      If TB\crook[i] <> ct\rook[i] : TB\crook[i] = ct\rook[i] : EndIf
      If TB\cempty[i] <> ct\emp[i] : TB\cempty[i] = ct\emp[i] : EndIf
      If TB\cking[i] <> ct\kin[i] : TB\cking[i] = ct\kin[i] : EndIf
    Next
  EndIf
  *p\castle = rights
  *p\key = *p\key ! TB\zcastle[rights]
  *p\ep = -1
  s = StringField(fen, 4, " ")
  If Len(s) = 2
    i = Asc(Left(s, 1)) - 97 + ((Asc(Mid(s, 2, 1)) - 49) * 8)
    If i >= 0 And i < 64
      If i >> 3 = 5 - (*p\stm * 3) And *p\b[i ! 8] = (*p\stm ! 1) * 6 And *p\b[i] = #EMPTY And TB\pawn[((*p\stm ! 1) * 64) + i] & *p\t[#P] & *p\c[*p\stm]
        *p\ep = i : *p\key = *p\key ! TB\zep[i]
      EndIf
    EndIf
  EndIf
  *p\fifty = Val(StringField(fen, 5, " "))
  Finish(*p)
  If AttackersTo(*p, *p\ksq[*p\stm ! 1], *p\c[0] | *p\c[1]) & *p\c[*p\stm] : ProcedureReturn 0 : EndIf
  ProcedureReturn 1
EndProcedure

Procedure.s GetFen(*p.PosT)
  Protected r, f, e, s.s, pc
  For r = 7 To 0 Step -1
    e = 0
    For f = 0 To 7
      pc = *p\b[(r * 8) + f]
      If pc = #EMPTY : e + 1 : Else
        If e : s + Str(e) : e = 0 : EndIf
        s + Mid("PNBRQKpnbrqk", pc + 1, 1)
      EndIf
    Next
    If e : s + Str(e) : EndIf
    If r : s + "/" : EndIf
  Next
  s + " " + Mid("wb", *p\stm + 1, 1) + " "
  If *p\castle = 0 : s + "-" : EndIf
  For r = 0 To 3
    If *p\castle & (1 << r) : s + Mid("KQkq", r + 1, 1) : EndIf
  Next
  If *p\ep >= 0 : s + " " + SqName(*p\ep) : Else : s + " -" : EndIf
  ProcedureReturn s + " " + Str(*p\fifty) + " 1"
EndProcedure

Structure PerftStack
  p.PosT[16]
  l.MoveItem[4096]
EndStructure

Procedure.q Perft(*s.PerftStack, d.i, ply.i)
  Protected n, i, r.q, *l.MoveArr = @*s\l[ply * 256]
  n = GenMoves(@*s\p[ply], *l, 0, #GEN_ALL)
  If d <= 1 : ProcedureReturn n : EndIf
  For i = 0 To n - 1
    MakeMove(@*s\p[ply], @*s\p[ply + 1], *l\i[i]\m)
    r + Perft(*s, d - 1, ply + 1)
  Next
  ProcedureReturn r
EndProcedure

Procedure KeepAwake()                                ; no standby while this program runs
  Protected l = OpenLibrary(#PB_Any, "kernel32.dll")
  If l : CallFunction(l, "SetThreadExecutionState", $80000001) : EndIf
EndProcedure

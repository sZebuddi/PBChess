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

Procedure PackPos(*p.PosT, *r.TrainRec, score.i)
  Protected bb.q = *p\c[0] | *p\c[1], i
  FillMemory(*r, SizeOf(TrainRec))
  *r\occ = bb
  While bb
    *r\pcs[i >> 1] = *r\pcs[i >> 1] | (*p\b[Lsb(bb)] << ((i & 1) * 4))
    bb & (bb - 1) : i + 1
  Wend
  *r\score = score : *r\stm = *p\stm
EndProcedure

Global *Seeds, NSeeds.q                              ; endgame starting positions, taken from earlier games

Procedure LoadSeeds(file.s)                          ; keeps balanced positions with 5-14 pieces
  Protected f = ReadFile(#PB_Any, file, #PB_File_SharedRead), *m, *r.TrainRec, i.q, n.q, c
  If f = 0 : PrintN("cannot read " + file) : End 1 : EndIf
  n = Lof(f) / SizeOf(TrainRec) : *m = AllocateMemory(Lof(f) + 64) : ReadData(f, *m, Lof(f)) : CloseFile(f)
  *Seeds = ReAllocateMemory(*Seeds, ((NSeeds + n) * SizeOf(TrainRec)) + 64)
  For i = 0 To n - 1
    *r = *m + (i * SizeOf(TrainRec)) : c = Popc(*r\occ)
    If c >= 5 And c <= 14 And *r\score < 300 And *r\score > -300
      CopyMemory(*r, *Seeds + (NSeeds * SizeOf(TrainRec)), SizeOf(TrainRec)) : NSeeds + 1
    EndIf
  Next
  FreeMemory(*m)
EndProcedure

Procedure.s RecFen(*r.TrainRec)
  Protected Dim b.s(63), bb.q = *r\occ, i, n, x, e, s.s
  While bb
    b(Lsb(bb)) = Mid("PNBRQKpnbrqk", ((*r\pcs[n >> 1] >> ((n & 1) * 4)) & 15) + 1, 1)
    bb & (bb - 1) : n + 1
  Wend
  For i = 7 To 0 Step -1
    e = 0
    For x = 0 To 7
      If b((i * 8) + x) = "" : e + 1
      Else
        If e : s + Str(e) : e = 0 : EndIf
        s + b((i * 8) + x)
      EndIf
    Next
    If e : s + Str(e) : EndIf
    If i : s + "/" : EndIf
  Next
  ProcedureReturn s + " " + Mid("wb", *r\stm + 1, 1) + " - - 0 1"
EndProcedure

Procedure PlayRoot(*t.ThreadT, m.i)                  ; advance the game
  MakeMove(@*t\pos[0], @*t\pos[1], m)
  CopyPos(@*t\pos[0], @*t\pos[1])
  If *t\pos[0]\fifty = 0 : *t\base = 0 : Else : *t\base + 1 : EndIf
  *t\keys[*t\base] = *t\pos[0]\key
EndProcedure

Procedure.i RootDraw(*t.ThreadT)
  Protected k = *t\base, i, c
  If *t\pos[0]\fifty >= 100 Or InsufficientMaterial(@*t\pos[0]) : ProcedureReturn 1 : EndIf
  For i = 4 To IMin(k, *t\pos[0]\fifty) Step 2
    If *t\keys[k - i] = *t\pos[0]\key : c + 1 : EndIf
  Next
  ProcedureReturn Bool(c >= 2)
EndProcedure

Procedure GenThread(*g.GenT)
  Protected *t.ThreadT = *g\t, f, rnd.q, i, n, m, sc, res, ply, *buf.TrainRec, *r.TrainRec, cnt, wins, draws, tend.q, ws, eg
  Protected mem = AllocateMemory((16384 * 64) + 64)
  *t\tt = (mem + 63) & ~63 : *t\ttn = 16384
  *t\silent = 2 : *t\softNodes = *g\soft : *t\nodeLimit = *g\soft * 8
  *buf = AllocateMemory(1024 * SizeOf(TrainRec))
  QueryPerformanceCounter_(@rnd) : rnd = rnd * 7919 + (*g\id * 104729) + Date() * 31
  For i = 0 To 20 : NextRnd(@rnd) : Next
  f = CreateFile(#PB_Any, *g\file) : FileBuffersSize(f, 1 << 20)
  tend = NowMs() + (*g\secs * 1000)
  While NowMs() < tend
    eg = Bool(NSeeds And Shr(NextRnd(@rnd), 40) % 100 < 30)       ; endgame practice, played to the finish
    If eg
      If SetFen(@*t\pos[0], RecFen(*Seeds + ((Shr(NextRnd(@rnd), 20) % NSeeds) * SizeOf(TrainRec)))) = 0 : Continue : EndIf
    Else
      SetFen(@*t\pos[0], #STARTFEN)
    EndIf
    *t\base = 0 : *t\keys[0] = *t\pos[0]\key
    n = 7 + (Shr(NextRnd(@rnd), 40) & 1) + (Shr(NextRnd(@rnd), 40) & 1)
    If eg : n = 1 + (Shr(NextRnd(@rnd), 40) & 1) : EndIf
    For i = 1 To n
      If RootMoves(*t, "") = 0 : Break : EndIf
      PlayRoot(*t, *t\rm[Shr(NextRnd(@rnd), 33) % *t\nrm]\m)
    Next
    cnt = 0 : wins = 0 : draws = 0 : ply = 0 : res = -1
    Repeat
      If RootMoves(*t, "") = 0
        res = 1 : If *t\pos[0]\checkers : res = *t\pos[0]\stm * 2 : EndIf
        Break
      EndIf
      If RootDraw(*t) : res = 1 : Break : EndIf
      Iterate(*t)
      m = *t\rm[0]\m : sc = *t\bestScore : ws = sc
      If *t\pos[0]\stm : ws = -sc : EndIf
      If ply = 0 And (sc > 350 Or sc < -350) : Break : EndIf
      If *t\pos[0]\checkers = 0 And IsNoisy(m) = 0 And sc < 3000 And sc > -3000 And cnt < 1024 And (Abs(wins) < 4 Or ply % 6 = 0)
        PackPos(@*t\pos[0], *buf + (cnt * SizeOf(TrainRec)), ws) : cnt + 1
      EndIf
      If ws > 2000 : wins + 1 : ElseIf ws < -2000 : wins - 1 : Else : wins = 0 : EndIf
      If eg = 0 And ply > 80 And ws < 8 And ws > -8 : draws + 1 : Else : draws = 0 : EndIf
      If (wins >= 4 And eg = 0) Or sc >= #MATEIN And ws > 0 Or sc <= -#MATEIN And ws > 0 : res = 2 : Break : EndIf
      If (wins <= -4 And eg = 0) Or sc >= #MATEIN Or sc <= -#MATEIN : res = 0 : Break : EndIf
      If draws >= 10 Or ply > 400
        res = 1 : If wins >= 4 : res = 2 : ElseIf wins <= -4 : res = 0 : EndIf
        Break
      EndIf
      PlayRoot(*t, m)
      ply + 1
    ForEver
    TTGen = (TTGen + 1) & 31
    If res >= 0 And cnt
      For i = 0 To cnt - 1 : *r = *buf + (i * SizeOf(TrainRec)) : *r\res = res : Next
      WriteData(f, *buf, cnt * SizeOf(TrainRec))
      *g\count + cnt : *g\games + 1
    EndIf
  Wend
  CloseFile(f)
EndProcedure

Procedure DataGen(name.s, threads.i, secs.i, soft.i)
  Protected Dim g.GenT(threads), i, n.q, gm.q
  KeepAwake()   ; no standby while this runs
  For i = 0 To threads - 1
    g(i)\t = NewThread(1) : g(i)\id = i + 1 : g(i)\secs = secs : g(i)\soft = soft : g(i)\file = name + "_" + Str(i) + ".bin"
    g(i)\thread = CreateThread(@GenThread(), @g(i))
  Next
  For i = 0 To threads - 1 : WaitThread(g(i)\thread) : n + g(i)\count : gm + g(i)\games : Next
  PrintN("datagen: " + Str(gm) + " games, " + Str(n) + " positions")
EndProcedure

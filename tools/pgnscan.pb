; pgnscan <file.pgn> : one tab separated line per half move
; game, round, result, ply, side, move, mover, score written in the PGN, depth, pieces left (without pawns/kings), material (white-black), FEN before the move
EnableExplicit
XIncludeFile "../src/core.pbi"
OpenConsole() : InitTables()
Global p.PosT, q.PosT, *l.MoveArr = AllocateMemory(4096), game, round.s, white.s, black.s, res.s, ply, out.s, pend.s

Procedure.i San(s.s)                                 ; SAN -> move
  Protected n = GenMoves(@p, *l, 0, #GEN_ALL), i, m, pc = 0, promo = -1, f = -1, r = -1, t, k, c, hit, fl
  s = ReplaceString(ReplaceString(ReplaceString(ReplaceString(ReplaceString(s, "+", ""), "#", ""), "x", ""), "!", ""), "?", "")
  If Left(s, 3) = "O-O"
    fl = #F_OO : If Left(s, 5) = "O-O-O" : fl = #F_OOO : EndIf
    For i = 0 To n - 1 : If *l\i[i]\m >> 12 = fl : ProcedureReturn *l\i[i]\m : EndIf : Next
    ProcedureReturn 0
  EndIf
  k = FindString(s, "=") : If k : promo = FindString("NBRQ", Mid(s, k + 1, 1)) - 1 : s = Left(s, k - 1) : EndIf
  k = FindString("NBRQK", Left(s, 1)) : If k : pc = k : s = Mid(s, 2) : EndIf
  If Len(s) < 2 : ProcedureReturn 0 : EndIf
  t = Asc(Mid(s, Len(s) - 1, 1)) - 97 + ((Asc(Right(s, 1)) - 49) * 8)
  For i = 1 To Len(s) - 2
    c = Asc(Mid(s, i, 1)) : If c >= 97 : f = c - 97 : Else : r = c - 49 : EndIf
  Next
  For i = 0 To n - 1
    m = *l\i[i]\m
    If (m >> 6) & 63 <> t Or p\b[m & 63] % 6 <> pc : Continue : EndIf
    If f >= 0 And (m & 7) <> f : Continue : EndIf
    If r >= 0 And ((m & 63) >> 3) <> r : Continue : EndIf
    If m & $8000 : If (m >> 12) & 3 <> promo : Continue : EndIf : EndIf
    ProcedureReturn m
  Next
  ProcedureReturn 0
EndProcedure

Procedure Flush()
  If pend <> "" : PrintN(pend) : pend = "" : EndIf
EndProcedure

Procedure Movetext(s.s)
  Protected i = 1, w.s, c.s, m, k, e.s, mat, j, a.s, b
  SetFen(@p, #STARTFEN) : ply = 0
  While i <= Len(s)
    c = Mid(s, i, 1)
    If c = " " : i + 1 : Continue : EndIf
    If c = "{"
      k = FindString(s, "}", i) : If k = 0 : Break : EndIf
      a = Mid(s, i + 1, k - i - 1) : i = k + 1
      j = FindString(a, ")")                          ; score follows the closing bracket of the line
      If j : a = Trim(Mid(a, j + 1)) : EndIf
      If pend <> "" And FindString(a, "/")
        e = StringField(a, 1, " ")
        pend = ReplaceString(ReplaceString(pend, "<S>", StringField(e, 1, "/")), "<D>", StringField(e, 2, "/"))
      EndIf
      Continue
    EndIf
    k = FindString(s, " ", i) : If k = 0 : k = Len(s) + 1 : EndIf
    j = FindString(s, "{", i) : If j And j < k : k = j : EndIf
    w = Mid(s, i, k - i) : i = k
    If Right(w, 1) = "." Or w = "*" Or w = "1-0" Or w = "0-1" Or w = "1/2-1/2" : Continue : EndIf
    m = San(w)
    If m = 0 : Flush() : PrintN("# game " + Str(game) + " cannot read '" + w + "' at " + GetFen(@p)) : Break : EndIf
    Flush()
    mat = 0
    For j = 0 To 4 : b = Popc(p\t[j] & p\c[0]) - Popc(p\t[j] & p\c[1]) : mat + (b * Val(StringField("1 3 3 5 9", j + 1, " "))) : Next
    a = white : If p\stm : a = black : EndIf
    pend = Str(game) + #TAB$ + round + #TAB$ + res + #TAB$ + Str(ply) + #TAB$ + Mid("wb", p\stm + 1, 1) + #TAB$ + w + #TAB$ + Left(a, 6) + #TAB$ + "<S>" + #TAB$ + "<D>" + #TAB$ + Str(Popc(p\t[1] | p\t[2] | p\t[3] | p\t[4])) + #TAB$ + Str(mat) + #TAB$ + GetFen(@p)
    MakeMove(@p, @q, m) : CopyPos(@p, @q) : ply + 1
  Wend
  Flush()
EndProcedure

Define f = ReadFile(#PB_Any, ProgramParameter(0), #PB_File_SharedRead), line.s, body.s, tag.s
If f = 0 : PrintN("cannot open file") : End 1 : EndIf
While Eof(f) = 0
  line = Trim(ReadString(f))
  If Left(line, 1) = "["
    If body <> "" : Movetext(body) : body = "" : EndIf
    tag = StringField(line, 2, Chr(34))
    Select Mid(StringField(line, 1, " "), 2)
      Case "Event" : game + 1
      Case "Round" : round = tag
      Case "White" : white = tag
      Case "Black" : black = tag
      Case "Result" : res = tag
    EndSelect
  ElseIf line <> "" : body + " " + line : EndIf
Wend
If body <> "" : Movetext(body) : EndIf
End

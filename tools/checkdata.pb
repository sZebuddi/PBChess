; checkdata <files...> : validates training records and prints statistics
#NONET = 1
EnableExplicit
XIncludeFile "../src/core.pbi"
XIncludeFile "../src/eval.pbi"
XIncludeFile "../src/search.pbi"
XIncludeFile "../src/datagen.pbi"
OpenConsole()
Define a, f, n, i, k, c, pc, bad, kw, kb, *m, *r.TrainRec, w, d, l, big, first
For a = 0 To CountProgramParameters() - 1
  f = ReadFile(#PB_Any, ProgramParameter(a)) : n = Lof(f) / 32 : *m = AllocateMemory(Lof(f)) : ReadData(f, *m, Lof(f)) : CloseFile(f)
  bad = 0 : w = 0 : d = 0 : l = 0 : big = 0 : first = -1
  For i = 0 To n - 1
    *r = *m + (i * 32) : c = Popc(*r\occ) : kw = 0 : kb = 0
    For k = 0 To c - 1
      If k > 31 : Break : EndIf
      pc = (*r\pcs[k >> 1] >> ((k & 1) * 4)) & 15
      If pc = 5 : kw + 1 : ElseIf pc = 11 : kb + 1 : ElseIf pc > 11 : kw + 100 : EndIf
    Next
    If kw <> 1 Or kb <> 1 Or c > 32 Or *r\stm > 1 Or *r\res > 2
      bad + 1
      If first < 0 : first = i : PrintN("record " + Str(i) + " occ " + Hex(*r\occ) + " kings " + Str(kw) + "/" + Str(kb) + " count " + Str(c) + " stm " + Str(*r\stm) + " res " + Str(*r\res)) : EndIf
    EndIf
    If *r\res = 2 : w + 1 : ElseIf *r\res = 1 : d + 1 : Else : l + 1 : EndIf
  Next
  PrintN(ProgramParameter(a) + ": " + Str(n) + " records, bad " + Str(bad) + "  W/D/L " + Str(w) + "/" + Str(d) + "/" + Str(l))
  FreeMemory(*m)
Next

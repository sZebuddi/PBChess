; checkdata <files...> : validates training records and prints statistics

#NONET = 1
EnableExplicit
XIncludeFile "../src/core.pbi"
XIncludeFile "../src/eval.pbi"
XIncludeFile "../src/search.pbi"
XIncludeFile "../src/datagen.pbi"
OpenConsole()

Define a, f, n, i, k, c, iPc2, giBad, iKw, iKb, *m.Integer, *r.TrainRec, w, d, l, iBig, iFirst

For a = 0 To CountProgramParameters() - 1
	f	= ReadFile(#PB_Any, ProgramParameter(a))
	n	= Lof(f) / 32
	*m	= AllocateMemory(Lof(f))
	ReadData(f, *m, Lof(f))
	CloseFile(f)

	giBad	= 0
	w		= 0
	d		= 0
	l		= 0
	iBig	= 0
	iFirst	= -1

	For i = 0 To n - 1
		*r	= *m + (i * 32)
		c	= iPopc(*r\occ)
		iKw	= 0
		iKb	= 0

		For k = 0 To c - 1

			If k > 31
				Break
			EndIf

			iPc2 = (*r\pcs[k >> 1] >> ((k & 1) * 4)) & 15

			If iPc2 = 5
				iKw + 1
			ElseIf iPc2 = 11
				iKb + 1
			ElseIf iPc2 > 11
				iKw + 100
			EndIf

		Next

		If iKw <> 1 Or iKb <> 1 Or c > 32 Or *r\stm > 1 Or *r\res > 2
			giBad + 1

			If iFirst < 0
				iFirst = i

				PrintN("record " + Str(i) + " occ " + Hex(*r\occ) + " kings " + Str(iKw) + "/" + Str(iKb) + " count " + Str(c) + " stm " + Str(*r\stm) + " res " + Str(*r\res))
			EndIf

		EndIf

		If *r\res = 2
			w + 1
		ElseIf *r\res = 1
			d + 1
		Else
			l + 1
		EndIf

	Next

	PrintN(ProgramParameter(a) + ": " + Str(n) + " records, bad " + Str(giBad) + "  W/D/L " + Str(w) + "/" + Str(d) + "/" + Str(l))

	FreeMemory(*m)
Next

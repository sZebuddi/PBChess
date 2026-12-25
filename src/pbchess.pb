; ============================================================================
;  PBChess - UCI chess engine for PureBasic 6.x, C backend, Windows x64
;  Build:  build.cmd src\pbchess.pb PBChess.exe
; ============================================================================
EnableExplicit
CompilerIf Defined(NONET, #PB_Constant) = 0
	#NONET = 0
CompilerEndIf

XIncludeFile "core.pbi"
XIncludeFile "eval.pbi"
XIncludeFile "search.pbi"
XIncludeFile "datagen.pbi"
XIncludeFile "uci.pbi"


Procedure.i iLoadNet(sFile.s)
	Protected f = ReadFile(#PB_Any, sFile, #PB_File_SharedRead), *m.Integer

	If f = 0
		ProcedureReturn 0
	EndIf

	If Lof(f) = SizeOf(NetT)
		*m		= iNeedMem(SizeOf(NetT) + 64)		; kept until the program ends
		*gpNet	= (*m + 63) & ~63
		giNetOK	= Bool(ReadData(f, *gpNet, SizeOf(NetT)) = SizeOf(NetT))
	EndIf

	CloseFile(f)
	ProcedureReturn giNetOK
EndProcedure


CompilerIf #NONET = 0

	DataSection
		NetStart:
		IncludeBinary "../net/pbchess.nnue"
		NetEnd:
	EndDataSection

CompilerEndIf

OpenConsole()

InitTables()

InitHce()

InitSearch()

iAllocTT(giOptHash)

SetThreads(1)
CompilerIf #NONET = 0

	If ?NetEnd - ?NetStart = SizeOf(NetT)
		Define *pNetmem.Integer = iNeedMem(SizeOf(NetT) + 64)

		*gpNet = (*pNetmem + 63) & ~63
		CopyMemory(?NetStart, *gpNet, SizeOf(NetT))

		giNetOK = 1
	EndIf

CompilerEndIf

If CountProgramParameters() And ProgramParameter(0) = "net"     ; "net <file> ...": try another network

	If iLoadNet(ProgramParameter(1)) = 0
		PrintN("cannot load network " + ProgramParameter(1))
		End 1
	EndIf

EndIf

iCmdPosition("startpos")

Define iArgi.i = 0

If ProgramParameter(0) = "net"
	iArgi = 2
EndIf

Select ProgramParameter(iArgi)

	Case "bench" : Bench(iIMax(Val(ProgramParameter(iArgi + 1)), 12))

	Case "datagen"                                     ; datagen <file prefix> <threads> <seconds> <soft nodes> [files with endgame seeds...]
		Define iSdi.i

		For iSdi = iArgi + 5 To CountProgramParameters() - 1
			LoadSeeds(ProgramParameter(iSdi))
		Next

		DataGen(ProgramParameter(iArgi + 1), Val(ProgramParameter(iArgi + 2)), Val(ProgramParameter(iArgi + 3)), Val(ProgramParameter(iArgi + 4)))

	Default : UciLoop()

EndSelect

End

; IDE Options = PureBasic 6.50 (Windows - x64)
; CursorPosition = 50
; FirstLine = 50
; Folding = -
; EnableXP
; DPIAware
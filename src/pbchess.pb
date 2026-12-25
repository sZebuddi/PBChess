; ============================================================================
;  PBChess - UCI chess engine for PureBasic 6.x, C backend, Windows x64
;  Build:  build.cmd src\pbchess.pb PBChess.exe
; ============================================================================
EnableExplicit
CompilerIf Defined(NONET, #PB_Constant) = 0 : #NONET = 0 : CompilerEndIf

XIncludeFile "core.pbi"
XIncludeFile "eval.pbi"
XIncludeFile "search.pbi"
XIncludeFile "datagen.pbi"
XIncludeFile "uci.pbi"

Procedure.i LoadNet(file.s)
  Protected f = ReadFile(#PB_Any, file, #PB_File_SharedRead), *m
  If f = 0 : ProcedureReturn 0 : EndIf
  If Lof(f) = SizeOf(NetT)
    *m = AllocateMemory(SizeOf(NetT) + 64) : *Net = (*m + 63) & ~63
    NetOK = Bool(ReadData(f, *Net, SizeOf(NetT)) = SizeOf(NetT))
  EndIf
  CloseFile(f)
  ProcedureReturn NetOK
EndProcedure

CompilerIf #NONET = 0
  DataSection
    NetStart:
    IncludeBinary "../net/pbchess.nnue"
    NetEnd:
  EndDataSection
CompilerEndIf

OpenConsole()
InitTables() : InitHce() : InitSearch()
AllocTT(OptHash) : SetThreads(1)
CompilerIf #NONET = 0
  If ?NetEnd - ?NetStart = SizeOf(NetT)
    Define *netmem = AllocateMemory(SizeOf(NetT) + 64)
    *Net = (*netmem + 63) & ~63
    CopyMemory(?NetStart, *Net, SizeOf(NetT)) : NetOK = 1
  EndIf
CompilerEndIf
If CountProgramParameters() And ProgramParameter(0) = "net"     ; "net <file> ...": try another network
  If LoadNet(ProgramParameter(1)) = 0 : PrintN("cannot load network " + ProgramParameter(1)) : End 1 : EndIf
EndIf
CmdPosition("startpos")

Define argi.i = 0
If ProgramParameter(0) = "net" : argi = 2 : EndIf
Select ProgramParameter(argi)
  Case "bench" : Bench(IMax(Val(ProgramParameter(argi + 1)), 12))
  Case "datagen"                                     ; datagen <file prefix> <threads> <seconds> <soft nodes> [files with endgame seeds...]
    Define sdi.i
    For sdi = argi + 5 To CountProgramParameters() - 1 : LoadSeeds(ProgramParameter(sdi)) : Next
    DataGen(ProgramParameter(argi + 1), Val(ProgramParameter(argi + 2)), Val(ProgramParameter(argi + 3)), Val(ProgramParameter(argi + 4)))
  Default : UciLoop()
EndSelect
End

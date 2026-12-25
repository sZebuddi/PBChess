# PBChess 1.1

A UCI chess engine written in PureBasic 6.50 for the **C backend** (Windows x64).
Needs a CPU with **AVX2 and BMI2** (Intel Haswell 2013+, AMD Zen 2020+ recommended; Zen 1/2 run but PEXT is slow there).

## Use
Download the zip from [Releases](https://github.com/sZebuddi/PBChess/releases/latest) and unpack it. Add `PBChess.exe` to any UCI program (Arena, Cute Chess, BanksiaGUI, ...). The network is inside the exe; no other files needed.

| Option | Default | |
|---|---|---|
| Hash | 64 | MB |
| Threads | 1 | up to 256 |
| MultiPV | 1 | |
| Ponder | false | |
| Move Overhead | 20 | ms kept back per move; raise it for online play |
| UCI_Chess960, UCI_ShowWDL, UCI_AnalyseMode, Clear Hash | | |

`go mate N` turns the selective pruning off, so forced mates are not overlooked.

Not included: opening book, endgame tablebases, UCI_LimitStrength.

Extra console commands: `bench [depth]`, `d` (FEN), `eval`, `wait`.

## Strength
100 games against Chess System Tal 2.07 (E1019 net, AVX2) in Arena 3.5.1, 60 s + 1 s, 4 threads each, with an opening book:
**1 win, 75 draws, 24 losses, 38.5 %, about 80 Elo behind** (95 % range 50 to 115). The games are in `games/PBChess-1.1-v-CSTal-2.07.pgn`;
the engine was still called ZChess 1.1 then, and only its name and `go mate` have changed since.

## Build
    .\build.cmd src\pbchess.pb PBChess.exe

`build.cmd` looks for `pbcompilerc.exe` in `Program Files\PureBasic\Compilers`; set `PBC` to its full path if yours is elsewhere.
In the IDE: choose the C backend compiler, Console executable, optimizer and thread-safe on.

## How it works
- `src/core.pbi` bitboards, PEXT sliders, strictly legal move generation, FEN, Chess960
- `src/eval.pbi` network 768 (king-mirrored) -> 512 x 2 -> 8 buckets, 16 bit AVX2, incremental; hand-written evaluation used only to bootstrap
- `src/search.pbi` hash table, PVS with aspiration windows, null move, LMR, singular extensions, ProbCut, futility/SEE/history pruning,
  continuation and correction history, Lazy SMP, time management
- `src/uci.pbi` protocol, `src/datagen.pbi` self-play data

The network was trained only on games PBChess played against itself; no outside data, networks or code.

## Tools (`.\build.cmd tools\x.pb x.exe`)
- `perft` move generator check, `ucitest <engine>` protocol check, `nntest`/`symtest <net>` network checks
- `match <A> <argsA|-> <B> <argsB|-> <pairs> <parallel> <go ...|tc:ms+inc> <options|-> <seed> <max seconds>`
- `PBChess.exe datagen <prefix> <threads> <seconds> <nodes>` makes training data
- `trainer <out> <epochs> <threads> <result weight %> <start|-> <files...>` trains (5 % result weight worked best)
- `hce.pb` engine without a network; `<engine> net <file>` tries another network

## License
MIT, by ZebnClaude; see [LICENSE](LICENSE). ZebnClaude is a partnership: Claude (Anthropic) wrote the code; its human partner asked for it, supplied the PC, ran the matches and found the weak spots.

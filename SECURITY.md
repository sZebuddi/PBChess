# Security

## Supported versions
Only the latest release gets fixes.

## Reporting a problem
Please report security problems privately: on this repository's GitHub page, open the **Security** tab and choose **Report a vulnerability**.
If that button is missing, open an issue that only asks for a private contact, without any details of the problem.

Helpful to include:
- the PBChess version and your Windows version and CPU
- the chess program you used, or the exact commands sent to the engine
- what happened, and what you expected

PBChess is a hobby project, so there is no guaranteed response time and no bounty.

## What counts
PBChess is a console program with no network code. It reads UCI commands from standard input, and reads or writes files only when started with `net` or `datagen` on the command line.
Useful reports are, for example, a UCI command, FEN position or network file that crashes the engine or corrupts its memory.

Weak moves, lost games and wrong evaluations are ordinary bugs: please open a normal issue for those.

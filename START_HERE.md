# doom-fire: start here

The Doom "fire" effect for the Acorn Archimedes, in ARM assembler (vasm). A small effect/demo
experiment.

| | |
|---|---|
| GitHub | https://github.com/kieranhj/doom-fire (public) |
| Local path | D:\archie\mine\doom-fire (moved from OneDrive\Archie\Repos\doom-fire on 2026-11-22) |
| Branch | master (only branch) |
| Last commit | 2020-09-17: Half screen resolution. |

## What's in here
- `doom-fire.asm`: the whole effect; `swis.h.asm`: RISC OS SWI numbers.
- `doom-fire.txt`: notes, the original JavaScript algorithm.
- `make.bat`: the build; `bin\vasmarm_std_win32.exe`: bundled vasm.
- `build\`: output (gitignored).

## Build and run
- `make`: runs `make.bat` (works, 2026-11-22). It assembles `build\doomfire.bin` and copies it to
  `..\..\Arculator_V2.0_Windows\hostfs\doomfire,ff8` (the D:\archie junction into D:\tools\archie).
- `make help` lists targets.
- Tools: only the bundled `bin\vasmarm_std_win32.exe`.
- Run: in Arculator 2.0, run `doomfire` from the HostFS filer.

## Local changes
- Working tree clean; no stashes; no snapshot branches.

## Status and next steps
- Last worked on 2020-02 (optimisation: two pixels per loop, unrolled to 8 pixels) and 2020-09
  (half screen resolution). No TODO or plan notes; README is empty.

## See also
- README.md (empty), doom-fire.txt.

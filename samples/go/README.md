# Go (baduk) against the computer

A Harbour-CUI sample: 9x9 / 13x13 / 19x19, a policy network on 9x9, openings learned from finished
games, every game kept as SGF in `games`.

The rules and the engine are not in this folder: they come from two libraries,
[hbgo](https://github.com/digikv/hbgo) and [hbnn](https://github.com/digikv/hbnn). Clone them **next
to Harbour-CUI** (the same parent folder), so that the folders look like this:

```
C:\projects\Harbour-CUI\samples\go\
C:\projects\hbgo\
C:\projects\hbnn\
```

```bat
cd C:\projects
git clone https://github.com/digikv/hbgo
git clone https://github.com/digikv/hbnn
```

Then build in this folder:

```bat
build              :: Windows: hbgo, hbnn (what changed), Harbour-CUI when not built yet, then go.exe
./build.sh         # Linux
```

`build all` builds the Harbour-CUI library again too. `hbmk2 go.hbp` alone works too once `hbgo` and `hbnn` are
built (`hbmk2 hbgo.hbp` in `hbgo`, `hbmk2 hbnn.hbp` in `hbnn`).

Without them `hbmk2 go.hbp` warns `Cannot find ../../../hbgo/hbgo.hbc` and the linker then reports
`undefined reference to HB_FUN_GO_SEED` and the other `GO_*` / `NN_*` functions.

`go -nonet` plays without the policy network.

The search runs on every processor (up to 8; `-threads=n` sets how many): hbgo grows a tree in each thread and sums them (C threads, go.exe needs no `-mt`). While you think the computer searches your position (pondering, up to a minute); your move then takes it into that part of the tree. `-noponder` makes it wait.

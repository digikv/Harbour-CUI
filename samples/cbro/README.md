# CBro

xBase database browser and file manager in character mode, built on Harbour-CUI.
Copyright (c) 2026 Srđan Dragojlović. Dual licensed: GNU GPL version 3 or later (`COPYING`), or a
commercial license from the author — see `LICENSE`; components: `THIRD-PARTY.md`.

Made as a successor to BroPlus by Peter Volz (SmartCode Programming): the same F1..F9 menus,
hot keys and status lines, written from scratch — no BroPlus source code is used.
Its GUI sibling is GBro (HWGUI).

## Download

Ready-to-run programs, no build needed: **[CBro 1.1.3 release](https://github.com/digikv/Harbour-CUI/releases/tag/cbro-1.1.3)**

| File | Platform |
|---|---|
| `cbro-1.1.3-win32.zip` | Windows (32-bit, runs on 64-bit Windows too) |
| `cbro-1.1.3-linux-x86_64.tar.gz` | Linux x86_64 (X11); needs `libx11-6`, `libodbc2` (unixODBC), `libgpm2` |

Unpack and run `cbro` (`cbro /DEMO` opens demo tables, `cbro /?` lists the parameters). Both are
the GPL build with the LetoDBf client. To build CBro yourself, see [Build](#build).

**Android**: **[ABro 1.1.3 release](https://github.com/digikv/Harbour-CUI/releases/tag/abro-1.1.3)**,
`abro-1.1.3.apk` (Android 7+, arm64): CBro as an Android app, drawn by Harbour-GUI. At the first
start it asks for "All files access" and then opens tables in Download (see
[Android](#android-abroapk)).

New in 1.1.3: Report Form to Word (`.docx`) and Excel (`.xlsx`); SQLite to DBF; the newer field
types (integer, autoincrement, double, currency, date-time, varchar, blob ...) in the structure
editor, with a list for the type and keys (+ Ins Del, Alt-A I D S T); the real number of rows an
SQLite statement changed; Alt-D no longer opens the Harbour debugger.

New in 1.1.2: the Windows program needs no `libsqlite3-0.dll` (SQLite is linked in), and the text
cursor no longer blinks in a browse or a list.

New in 1.1.1: the mouse wheel and two-finger scrolling on a touchpad work in the browse,
the lists and the memo editor (Windows and Linux).

New in 1.1: Indic scripts (Gujarati, Hindi, …) stay on the cell grid on Windows, and the bottom
line starts with the input language / IME mode (`HR`, `GU`, `ZH 中`, …), hidden in the taskbar
under the fullscreen window.

## What it does

- DBF tables (DBFCDX / DBFNTX) in floating windows, one per table; any data codepage
  (GlobalSet > Data Codepage, `/C:CP852`)
- LetoDB / LetoDBf servers (`leto://host:port/path/file.dbf`, Ctrl-L lists the server's files)
- files are chosen in the library's file dialog (HTFileDialog): a folder tree, the files in columns
  (sort by name, extension, date, size), the types, the recent folders; the files of a LetoDB server
  are shown in the same dialog
- SQL: SQLite files and ODBC data sources (Ctrl-Q); SELECT opens a window, other statements run
- SQLite to DBF (Database menu): the tables of a SQLite database become DBF tables
- Excel: open a sheet as a table, Copy To / Export writes `.xlsx`, Append From reads a sheet
  (through the XLSX class, https://github.com/digikv/xlsx)
- Scripts: `.prg` compiled in memory or `.hrb` (Alt-K, Script Editor, `/P:script.prg`)
- Dynamic indexes: unique keys (Shift-F6), descending order (Alt-F6), custom indexes with keys
  added / removed by hand (Ctrl-F8 / Ctrl-F9)
- Memos holding JSON, arrays (nested, edited as Harbour literals), dates, numbers, logicals
- BroPlus colors: the original BroPlus color set and DOS palette is the default theme
- Indexes, scopes, filters, relations (master-detail), color conditions, views (`.cbv`),
  structure editor (also the newer field types: integer, autoincrement, double, currency,
  date-time, modification time, row version, varchar, blob), Copy To / Append From / Replace / Count / Sum / Pack / Zap / Reindex,
  Label and Report Form (a report also to Word `.docx` or Excel `.xlsx`), List to file / printer,
  calculator, expression evaluator, help

## Build

### Tools used

CBro 1.1.3 was built and tested with:

| | Windows | Linux |
|---|---|---|
| OS | Windows 11 Pro (10.0.26300) | Ubuntu 24.04.5 LTS (WSL 2), X11 / Xvfb |
| Harbour | 3.2.1dev r2610242111 — github.com/harbour/core, commit `694428e` (2026-10-24), built 2026-11-17 in `D:\tools\harbour-core` | the same commit, built in `/opt/harbour-core` |
| C compiler | MinGW-w64 GCC 16.2.0, 32-bit (`i686-w64-mingw32`, MSYS2 `mingw32`, "Rev6"), GNU windres 2.47 | GCC 13.3.0 (Ubuntu 13.3.0-6ubuntu2~24.04.1), 64-bit |
| GT driver | gtwvt (window, Consolas) | gtxwc (X11 window) |
| Packages | — | `libx11-dev`, `unixodbc-dev` 2.3.12 (sddodbc), `xfonts-base`; `xfonts-unifont` for CJK |

Harbour comes from https://github.com/harbour/core; build it as its README describes
(`win-make.exe` with MinGW on Windows, `make` on Linux).

Every part is compiled with that same Harbour: the Harbour-CUI library, the LETO client and CBro.
Libraries built with another Harbour version must be built again.

### What CBro links

- Harbour-CUI: `hbtui.hbp` in the repository root (`../../hbtui.hbc`)
- Harbour contribs: hbmzip, hbziparc, hbmemio, rddsql, sddodbc, sddsqlt3 (with SQLite), on Windows also hbwin
- the XLSX class: `../../../xlsx/XLSXClass.prg` (https://github.com/digikv/xlsx next to the
  repository - `build.bat` clones it when git is there, `build.bat update` pulls it); in another
  folder: `set CBRO_XLSXDIR=<folder>` before `build.bat`, or
  `hbmk2 cbro.hbp -env:CBRO_XLSXOWN=yes <folder>/XLSXClass.prg`. Without the class CBro is built
  without Excel (also `-env:CBRO_NOXLSX=yes`). See also [docs/BUILD.md](../../docs/BUILD.md).
- the LETO client library `librddleto.a`: LetoDBf (default) from `lib/<platform>/letodbf`, or
  LetoDB from `lib/<platform>/letodb` (`<platform>` = `win` | `linux`)

Build switches (hbmk2 `-env:`):

| Switch | Effect |
|---|---|
| `-env:CBRO_NOXLSX=yes` | without Excel (.xlsx), also when the XLSX class is next to the repository |
| `-env:CBRO_LETODB=yes` | the LetoDB client instead of LetoDBf (both are the LETO driver: only one per program) |
| `-env:CBRO_NOCOMPILER=yes` | without the Harbour compiler (GPL, no linking exception) — required for the commercial license; `.prg` scripts are then compiled by `harbour` next to CBro or in the PATH, `.hrb` scripts run as before |

### Windows

1. Harbour in `D:\tools\harbour-core` (32-bit MinGW, `bin\win\mingw\hbmk2.exe`); the MinGW
   compiler (`C:\msys64\mingw32\bin`) in the PATH. The contribs CBro needs are part of the Harbour
   build.
2. Harbour-CUI library, in the repository root (here `D:\projekti\Harbour-CUI`, with the XLSX class
   next to it in `D:\projekti\xlsx`):

   ```
   D:\tools\harbour-core\bin\win\mingw\hbmk2.exe hbtui.hbp
   ```

3. LETO client libraries (once; from the LetoDBf sources in `D:\letodbf`, LetoDB in `C:\letodb`),
   written into CBro's `lib` folder - the source folders are not changed:

   ```
   cd /d D:\letodbf
   mkdir D:\projekti\Harbour-CUI\samples\cbro\lib\win\letodbf\.hbmk
   D:\tools\harbour-core\bin\win\mingw\hbmk2.exe rddleto.hbp -oD:/projekti/Harbour-CUI/samples/cbro/lib/win/letodbf/rddleto -workdir=D:/projekti/Harbour-CUI/samples/cbro/lib/win/letodbf/.hbmk

   cd /d C:\letodb
   mkdir D:\projekti\Harbour-CUI\samples\cbro\lib\win\letodb\.hbmk
   D:\tools\harbour-core\bin\win\mingw\hbmk2.exe rddleto.hbp -oD:/projekti/Harbour-CUI/samples/cbro/lib/win/letodb/rddleto -workdir=D:/projekti/Harbour-CUI/samples/cbro/lib/win/letodb/.hbmk
   ```

4. CBro, in `samples\cbro`:

   ```
   build.bat                    LetoDBf client (GPL build, scripts compiled in memory)
   build.bat letodb             LetoDB client
   build.bat commercial         without the Harbour compiler (commercial license)
   build.bat commercial letodb
   build.bat update             git pull of the XLSX class first (git clone when it is missing)
   ```

   `build.bat` calls `D:\tools\harbour-core\bin\win\mingw\hbmk2.exe cbro.hbp` with the switches;
   the result is `cbro.exe` with the icon (`cbro.rc` / `cbro.ico`).

### Linux

Tested in WSL (Ubuntu 24.04) as root, Harbour in `/opt/harbour-core`.

1. Packages and Harbour with the contribs CBro needs:

   ```
   apt-get install -y build-essential git libx11-dev unixodbc-dev xfonts-base
   git clone https://github.com/harbour/core /opt/harbour-core
   cd /opt/harbour-core
   HB_BUILD_CONTRIBS="hbmzip hbziparc hbmemio rddsql sddsqlt3 sddodbc" make
   export PATH=/opt/harbour-core/bin/linux/gcc:$PATH
   ```

2. Repository, XLSX class and library:

   ```
   git clone <Harbour-CUI repository> ~/Harbour-CUI
   git clone https://github.com/digikv/xlsx ~/xlsx          (or copy XLSXClass.prg there)
   cd ~/Harbour-CUI && hbmk2 hbtui.hbp
   ```

   `samples/cbro` is not in the repository yet (git-ignored): copy it to `~/Harbour-CUI/samples/cbro`.

3. LETO client libraries (copy the LetoDBf / LetoDB sources first, so their folders stay as they are):

   ```
   L=~/Harbour-CUI/samples/cbro/lib/linux
   mkdir -p $L/letodbf/.hbmk $L/letodb/.hbmk
   cd ~/src/letodbf && hbmk2 rddleto.hbp -o$L/letodbf/rddleto -workdir=$L/letodbf/.hbmk
   cd ~/src/letodb  && hbmk2 rddleto.hbp -o$L/letodb/rddleto  -workdir=$L/letodb/.hbmk
   ```

4. CBro:

   ```
   cd ~/Harbour-CUI/samples/cbro
   hbmk2 cbro.hbp                                   LetoDBf client
   hbmk2 cbro.hbp -env:CBRO_LETODB=yes              LetoDB client
   hbmk2 cbro.hbp -env:CBRO_NOCOMPILER=yes          commercial build
   ./cbro
   ```

   The program needs an X display (gtxwc). ODBC needs unixODBC at run time; printing uses `lp`,
   OS commands `sh -c`. For CJK text install `xfonts-unifont` and build the "Unifont Cell" font
   (`tools/unifont-cell.sh` in the repository).

### Android (abro.apk)

<p align="center"><img src="../../docs/images/abro-android.png" width="80%" alt="CBro on Android"></p>

CBro as an Android app, drawn by Harbour-GUI (`tools/hbapk.hb` there; Windows commands, the
same works on Linux). Needs the Android SDK with the NDK, a JDK, Harbour built from source and
Harbour-GUI next to this repository.

1. Harbour and Harbour-CUI for Android (once): `hbrun ..\..\..\Harbour-GUI\tools\hbapk.hb -setup`
2. The contribs CBro needs, for Android (in Harbour's `contrib` folder; `HB_WITH_*` keep hbmk2
   from taking the host's headers). `HB_PLATFORM=android HB_COMPILER=clang` with
   `HB_USER_CFLAGS=--target=aarch64-linux-android24 -fPIC` for `hbrun make.hb hbmemio hbziparc rddsql`,
   then minizip, hbmzip, sqlite3 and sddsqlt3 directly:

   ```
   set T=-plat=android -comp=clang -cflag=--target=aarch64-linux-android24 -cflag=-fPIC
   set L=<harbour>\libndroid\clang
   set HB_WITH_SQLITE3=<harbour>\contribrd\sqlite3
   set HB_WITH_MINIZIP=<harbour>\contrib\hbmziprd\minizip
   set HB_WITH_ZLIB=<harbour>\srcrd\zlib
   hbmk2 hbmziprd\minizip\minizip.hbp %T% -o%L%\minizip
   hbmk2 hbmzip\hbmzip.hbp %T% -o%L%\hbmzip
   hbmk2 3rd\sqlite3\sqlite3.hbp %T% -o%L%\sqlite3
   hbmk2 sddsqlt3\sddsqlt3.hbp %T% -o%L%\sddsqlt3
   ```

   (the NDK's `bin` and a copy of its `llvm-ar.exe` named `ar.exe` on the PATH)
3. LetoDBf's client: `hbmk2 rddleto.hbp %T% -o<this folder>\libndroid\letodbfddleto`
4. The app:

   ```
   hbrun ..\..\..\Harbour-GUI\tools\hbapk.hb cbro.hbp -oabro.apk -name=ABro -id=org.harbour.abro -icon=cbro-android.png -landscape -storage
   adb install -r abro.apk
   ```

No ODBC on Android (SQLite is there). At the first start ABro asks for "All files access"
(`-storage`): then the file dialog opens tables in Download (and the rest of the shared
storage), shown at the top of its folder tree, next to the app's own folder.
Touch: tap = click, hold = right click, swipe = scroll, two-finger tap = keyboard, Back = Esc.

## Run

```
cbro                                   the Database Selection screen
cbro /DEMO                             demo tables CUSTOMER + ORDERS (made next to the program
                                       when missing; read-only folder: in TEMP)
cbro customer.dbf custid.cdx /X        a table with an index, EXCLUSIVE
cbro PopisDA.xlsx                      a sheet of a workbook
cbro leto://192.168.1.10:2812/data/x.dbf
cbro /?                                all parameters
```

Settings: GlobalSet > Save Global Settings writes `cbro.ini` next to the program.

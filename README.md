# Harbour-CUI

A Character User Interface (CUI) library for the [Harbour](https://harbour.github.io/) compiler:
overlapping windows, mouse, themes, Unicode and CJK text, and 45 widgets for business screens —
all in text mode, on Windows (`gtwvt`) and Linux (`gtxwc`), with Harbour core only (no `hbct`).

<p align="center">
  <img src="docs/images/windows.png" width="49%" alt="Overlapping windows: a form and two browses">
  <img src="docs/images/cbro.png" width="49%" alt="CBro: two related tables">
</p>
<p align="center">
  <img src="docs/images/cnc.png" width="49%" alt="CNC: a two-panel file manager">
  <img src="docs/images/cuibuilder.png" width="49%" alt="CuiBuilder: a project">
</p>
<p align="center">
  <img src="docs/images/theme_editor.png" width="49%" alt="The theme editor">
  <img src="docs/images/nebula.png" width="37%" alt="NEBULA RAID, a game in its own 8x8 font">
</p>
<p align="center">
  <img src="docs/images/abro-android.png" width="74%" alt="CBro on Android (abro.apk, drawn by Harbour-GUI)">
  <br><sub>CBro on Android: <a href="https://github.com/digikv/Harbour-CUI/releases/tag/abro-1.1.3">abro.apk</a>, drawn by <a href="https://github.com/digikv/Harbour-GUI">Harbour-GUI</a></sub>
</p>

## Highlights

- **Windows** — overlapping SaveScreen windows: drag, resize, maximize, minimize, shadows, click to raise, Ctrl+F6.
- **45 widgets** — GETs with full PICTURE / VALID / WHEN, browses with inline editing, combo and search boxes,
  a date picker, an amount field with a calculator, tree, splitter, property grid, file dialog, wizard,
  hex view, the live output of a command, charts, toasts, menus with hot keys, context menus.
- **Layouts** — box and grid layouts, size policies; every widget paints in its own coordinates.
- **Themes** — seven built-in themes with their 16-color palettes, own themes, a theme editor.
- **Unicode** — UTF-8 by default; Chinese, Japanese and Korean in two cells with IME input; Indic syllables.
- **Pixel fonts** — draw an 8×8 character set and build TrueType / X11 fonts from it, no external tools.

The full description: [docs/FEATURES.md](docs/FEATURES.md).

## Tools built with it

| Tool | What it is | Download |
|------|------------|----------|
| [CBro](samples/cbro/README.md) | xBase database browser, a successor to BroPlus: DBF, LetoDB/LetoDBf, SQL, Excel, scripts | [cbro-1.1.3](https://github.com/digikv/Harbour-CUI/releases/tag/cbro-1.1.3) |
| [ABro](samples/cbro/README.md#android-abroapk) | CBro for Android (arm64, Android 7+), drawn by Harbour-GUI: DBF, LetoDB/LetoDBf, SQLite, tables in Download | [abro-1.1.3](https://github.com/digikv/Harbour-CUI/releases/tag/abro-1.1.3) |
| [CEdit](samples/cedit/README.md) | text editor with the keys of HbEdit: tabs, find / replace, syntax highlighting, 35 codepages | [cedit-1.0.4](https://github.com/digikv/Harbour-CUI/releases/tag/cedit-1.0.4) |
| [CNC](samples/cnc/README.md) | two-panel file manager like Norton Commander: FTP, network drives, the editor of CEdit, hex view | [cnc-1.0.4](https://github.com/digikv/Harbour-CUI/releases/tag/cnc-1.0.4) |
| [CuiBuilder](samples/cuibuilder/README.md) | builds Harbour programs like HwBuilder; dialog and report designers, Git | [cuibuilder-1.0.3](https://github.com/digikv/Harbour-CUI/releases/tag/cuibuilder-1.0.3) |
| [NEBULA RAID](samples/game) | a fixed-screen shooter drawn only with its own 8×8 font | [nebula-raid-1.0](https://github.com/digikv/Harbour-CUI/releases/tag/nebula-raid-1.0) |

All releases: [github.com/digikv/Harbour-CUI/releases](https://github.com/digikv/Harbour-CUI/releases).
The tools are dual licensed: GPL-3+ or commercial.

## Quick Start

```bash
# Build the library
hbmk2 hbcui.hbp

# Build and run Hello World
cd samples/hello && hbmk2 hello.prg hbmk.hbm && ./hello
```

```harbour
#include "hbtui.ch"

PROCEDURE Main()

    LOCAL oApp := HTApplication():new(), oWin, oBtn

    ht_cuiSetupDisplay( oApp:rows(), oApp:cols() )
    oWin := HTMainWindow():new()
    oWin:setWindowTitle( "Hello" )
    HTLabel():new( "Hello, World!", oWin ):setGeometry( 2, 1, 20, 1 )
    oBtn := HTPushButton():new( "&Quit", oWin )
    oBtn:setGeometry( 2, 3, 10, 1 )
    oBtn:onClicked := {|| oApp:quit() }
    oWin:show()
    oApp:exec()

RETURN
```

Requirements: Harbour (core only); `gtwvt` on Windows, `gtxwc` on Linux (X core fonts:
`sudo apt install xfonts-base`). Building: [docs/BUILD.md](docs/BUILD.md); what the samples and the
tools use: [docs/DEPENDENCIES.md](docs/DEPENDENCIES.md); details: [docs/FEATURES.md](docs/FEATURES.md#requirements).

## Samples

| Sample | Description |
|--------|-------------|
| `hello` | Minimal HTMainWindow + HTLabel |
| `dialog` | HTDialog + HTMessageBox + toast results |
| `window` | Overlapping windows: a form with two HTGets and two editable HTBrowse grids (move, resize, raise, maximize, minimize, cell editing) |
| `browse` | HTBrowse data grid with inline editing |
| `controls` | Buttons, checkboxes, spinner, combo, list |
| `searchbox` | HTSearchBox: firms and accounts found by name, code or tax number (Latin finds Cyrillic) |
| `datepicker` | HTDatePicker: Serbian, US English and Chinese date fields with their calendars |
| `amount` | HTAmountEdit: an invoice (quantity, price, discount, total) and the calculator |
| `logview` | HTLogView: a command typed above runs, its output comes line by line; Ctrl-K stops it |
| `wizard` | HTWizard + HTStepper: an invoice in three steps, a check on each |
| `hexview` | HTHexView + HTBreadcrumb: a file in hex, its path to click |
| `sidebar` | HTSideBar: a navigation pane with groups and badges, the page beside it; folds to its icons |
| `get` | HTGet with PICTURE / VALID / WHEN |
| `layout` / `hbox_layout` / `grid_layout` | Layout managers |
| `editor` | HTLineEdit + HTTextEdit |
| `menu` | HTMenuBar + HTMenu |
| `progress` | Animated HTProgressBar |
| `charts` | HTSparkline (live, 4 rows) and HTBarChart, following the themes (F1–F7) |
| `business` | HTTreeView, HTSplitter, HTTagInput, HTMarkdownView, HTCommandPalette (Ctrl+P), HTPropertyGrid |
| `filedialog` | HTFileDialog: open one or several files, save as, choose a folder |
| `theme` | Switching among the seven built-in themes (F1–F7) |
| `theme_editor` | Change theme colors and the palette, add own themes, save them to `themes.json` |
| `unicode` | Chinese, Japanese, Korean, Gujarati, Hindi, Cyrillic and Greek text: IME input, two-cell characters, Indic syllables |
| `toast` | HTToast notifications |
| `fonteditor` | Pixel font editor for `.glyphs` files: draw with the mouse, preview, build TTF + X11 fonts (F9) |
| `game` | NEBULA RAID: a shooter drawn entirely with its own 8×8 font, held keys for moving and firing |
| `go` | Go (baduk) against the computer, 9x9 / 13x13 / 19x19, a policy network on 9x9, learns openings from finished games and keeps every game in `games`; needs [hbgo](https://github.com/digikv/hbgo) and [hbnn](https://github.com/digikv/hbnn) cloned next to Harbour-CUI: `build` in [samples/go](samples/go/README.md) builds them |
| `showcase` | Full controls demo |
| `cbro` | CBro, the database browser (own build: [samples/cbro](samples/cbro/README.md)) |
| `cedit` | CEdit, the text editor ([samples/cedit](samples/cedit/README.md)) |
| `cnc` | CNC, the file manager ([samples/cnc](samples/cnc/README.md)) |
| `cuibuilder` | CuiBuilder, the build tool and designers ([samples/cuibuilder](samples/cuibuilder/README.md)) |

```bash
cd samples/<name> && hbmk2 <name>.prg hbmk.hbm && ./<name>

# the window sample's source is window_01.prg
cd samples/window && hbmk2 window_01.prg hbmk.hbm && ./window_01

# the game's source is nebula.prg
cd samples/game && hbmk2 nebula.prg hbmk.hbm && ./nebula

# CBro has its own project (see samples/cbro/README.md)
cd samples/cbro && hbmk2 cbro.hbp && ./cbro
```

### The same programs as GUI programs (Windows, Linux)

[Harbour-GUI](https://github.com/digikv/Harbour-GUI) draws Harbour-CUI programs, unchanged, as
GPU windows (SDL3 + Dear ImGui) in a Windows 11 look. With Harbour-GUI next to Harbour-CUI
(`Harbour-CUI` and `Harbour-GUI` in one folder, any name, any drive; the GitHub zips'
`Harbour-CUI-main` / `Harbour-GUI-main` work as they are), `build-gui.bat` builds them, from a
plain `cmd` window:

```bat
rem every sample, as g<name>.exe next to it (showcase\gshowcase.exe, window\gwindow_01.exe, ...)
cd samples
build-gui
rem only these; a folder with more programs as folder\program
build-gui hello showcase menu\menu_01

rem the tools: gbro.exe, gnc.exe, gdit.exe, guibuilder.exe next to cbro.exe, cnc.exe, ...
cd samples\cbro       && build-gui
cd samples\cnc        && build-gui
cd samples\cedit      && build-gui
cd samples\cuibuilder && build-gui
```

The text mode programs stay as they are (the GUI objects go to `.hbmk\gui\<compiler>`).
`HB_COMPILER` picks the compiler: `mingw` (default), `mingw64`, `msvc`, `msvc64`, or `android`:

```bat
set HB_COMPILER=msvc64
build-gui hello
```

- `mingw` / `mingw64`: gcc of MSYS2 (`C:\msys64\mingw32` / `mingw64`), else from the PATH.
- `msvc` / `msvc64`: no Visual Studio prompt needed; when `cl.exe` is not on the PATH the
  `.bat` finds `vcvarsall.bat` (vswhere, or `VCVARS=...cvarsall.bat`) and calls it for x86 / x64.
- `android`: `<name>.apk` (the tools: `gdit.apk`, `gnc.apk`, `guibuilder.apk`, `abro.apk`) by
  Harbour-GUI's `tools\hbapk.hb` (NDK clang, arm64); the first time it also builds Harbour and
  Harbour-CUI for Android. Needs the Android SDK with the NDK, a JDK and Harbour built from source;
  contribs a program uses (cnc: hbtip, cbro: see its README) built for Android.

Every `.bat` brings the Harbour-CUI library up to date first (it builds incrementally, so after a
`git pull` only the changed sources are compiled; `build-gui all` in a tool's folder: everything
again). `HBMK2` (default: `D:	ools\harbour-corein\win\<compiler>\hbmk2.exe`, else the PATH)
and `HBGUI` (the Harbour-GUI folder) point elsewhere; all of this is in `samples\gui-env.bat`,
which the `.bat` files share. `samples\cbrouild-gui` takes the options of its `build.bat`
(`letodb`, `commercial`, `update`). The same with hbmk2 alone: add
`..\..\..\Harbour-GUI\hbimgui.hbc -gtnul -o<name>` to the usual command.

Linux: `build-gui.sh` next to each `.bat`, the same way (`cd samples && ./build-gui.sh`,
`samples/cbro/build-gui.sh letodb`, ...); it needs `libx11-dev`.

## Origin

The foundation of this project is taken from [tfonrouge/HBTui](https://github.com/tfonrouge/HBTui)
(Teo. USA, S.A. / Francisco Garcia Rodriguez and contributors). This repository continues that
work as **Harbour-CUI**, with a SaveScreen-based window layer (no `hbct` dependency), CUI-style
chrome, and further widget/event improvements.

Older standalone CUI helpers (`win.prg`, `cui.ch`) are kept under [`legacy/`](legacy/) for reference.

## License & Credits

- **Harbour-CUI library** is released under the [MIT License](LICENSE) — Copyright (c) 2021–2026 Srđan Dragojlović.
- **Included tools** (`CBro`, `CEdit`, `CNC`, `CuiBuilder`) are open-source under the GNU GPL v3 or later.
- **Widget framework foundation:** [tfonrouge/HBTui](https://github.com/tfonrouge/HBTui)
- **Harbour-CUI maintenance and CUI window evolution:** [digikv/Harbour-CUI](https://github.com/digikv/Harbour-CUI)

## Support & Donations

This project is developed and maintained in my spare time. If you find **Harbour-CUI**, **CBro**, **CEdit**, or any of the other tools helpful in your work, voluntary donations to support ongoing development are warmly appreciated:

- **PayPal:** `digikv@yahoo.com`


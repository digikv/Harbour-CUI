# Harbour-CUI features

The full description of the library; the short version is in the [README](../README.md).

## Widgets and features

**45 widgets** covering forms, data display, navigation, charts and feedback:

| Category | Widgets |
|----------|---------|
| Windows | HTMainWindow, HTDesktop, HTDialog (modal + button bar + draggable), HTMessageBox, HTWizard (a dialog in steps: the steps on top, Back / Next / Finish, a check per page), HTFileDialog (open / save / choose a folder: folder tree + file list with columns, filters, several files, recent folders) |
| Input | HTLineEdit (selection + clipboard), HTGet (full PICTURE/VALID/WHEN, Shift+arrow selection), HTTextEdit (multi-line, selection + clipboard), HTAmountEdit (an amount field: thousands grouped as you type, a fixed number of decimals, a range; F4 or `=` opens a calculator under the field, `+ * /` start an operation), HTCalculator (an adding machine with a tape, mouse or keys; `ht_calculator()`), HTSpinner, HTCheckList |
| Buttons | HTPushButton, HTCheckBox, HTRadioButton |
| Lists | HTListBox, HTComboBox (type-to-filter), HTSearchBox (search as you type: the matches in a list under the field with their details, arrows / Enter / Esc, x clears, + adds; Serbian Latin finds Cyrillic - after the searchbox of Digi knjigovodstvo), HTDatePicker (a date field that puts the separators in as you type, with a calendar: the week from Monday or Sunday, today, the keys or the mouse; 16 languages built in - names, format, first day - `setLang()` / `ht_dateDefaultLang()`), HTBrowse (TBrowse wrapper, inline cell editing: F2 / typing / double-click, typed values via the column PICTURE), HTTreeView (hierarchy with expand/collapse), HTTagInput (removable filter tags) |
| Business | HTSplitter (draggable panes), HTMarkdownView (help / README preview), HTCommandPalette (type-to-run, like Ctrl+P), HTPropertyGrid (Name \| Value inspectors) |
| Menus | HTMenuBar (`&` hot keys, Alt+letter, action shortcuts), HTMenu, HTContextMenu, HTAction |
| Layout | HTVBoxLayout, HTHBoxLayout, HTGridLayout |
| Display | HTLabel, HTFrame, HTProgressBar, HTStatusBar, HTSeparator, HTScrollBar, HTTabWidget, HTToolBar, HTStepper (the steps of a process in a row: done, current, to come), HTBreadcrumb (a path as parts to click), HTSideBar (a navigation pane down the side of a window, as in Windows 11 apps: items with icons, group headings, badges, items kept at the bottom; folds to its icons), HTHexView (bytes in hex and text, files of any size read in blocks, find text or hex, go to an offset), HTLogView (output that grows: runs a command and shows its output while it runs, no console window; colors by kind - error, warning, ok; follows the end, "N new" when scrolled up; find, F8 next error, Shift+arrows mark, Ctrl-C copy) |
| Charts | HTSparkline (live values, any height), HTBarChart (labels, compact values) - block characters, eight levels per row |
| Pictures | HTImage: RGB pixels drawn as a real picture over its cells (gtwvt / gtxwc, a child window of the GT window, no dependencies) - e.g. charts of [hbplot](https://github.com/digikv/hbplot) (`samples/plot`), or picture files: `loadFile()` / `setImageData()` read JPG, PNG, BMP, GIF, TGA, PSD, PNM (stb_image, vendored in `src/HTWindow/stb_image.h`, public domain / MIT), scaled to the widget by `setScaleMode()` (fit, stretch, fill, fit but not larger), looked at closer with `setZoom()` / `zoomIn()` / `zoomOut()` / `pan()` (up to 64x, sharp pixels from 3x), `rotate()` / `flip()`; `setInteractive( .T. )`: wheel zoom at the pointer, drag, double click fit / 100% (`samples/imageviewer`: also a slide show and picture info); a text fallback in a terminal |
| Feedback | HTToast (non-blocking notifications, auto-dismiss, stacking) |

**Event system** — `HTEventLoop` with priority queue, mouse tracking, task scheduling. On Windows/gtwvt, mouse is driven by a Win32 WndProc subclass with coalesced `WM_MOUSEMOVE`. A widget that returns `.T.` from `mouseDragWanted()` (drawing, dragging) gets every mouse move and the button up while a button is held, also outside it. See [docs/EVENT_SYSTEM.md](EVENT_SYSTEM.md).

**Viewport system** — `cui_wFormat()` / viewport remapping in `src/HTWindow/` so child widgets paint in local coordinates.

**Window stack** — overlapping SaveScreen windows composed in z-order over the desktop (`src/HTWindow/HTWinApi.prg`):

- Title-bar chrome: drag the title to move, `┘` resizes (content repaints live while the mouse button is held), `□` maximizes (`▫` restores), `─` minimizes, `×` closes. The buttons are three cells wide from a window width of 24; on a codepage without these symbols they fall back to `/ # _ x`.
- A click anywhere in a window brings it to the front (`widget:raise()`). The fullscreen `HTMainWindow` stays underneath as the application shell, and closing it ends the application.
- Ctrl+F6 / Ctrl+Shift+F6 activate the next / previous window from the keyboard (Alt+Tab is taken by Windows itself).
- Drop shadows follow every move and resize. A window covered by others paints into its own layer and never over the windows above it.
- The text cursor returns to the focused editor (`HTGet`, `HTLineEdit`, `HTTextEdit`) after any repaint, also when switching between windows. A click past the typed text in an `HTGet` lands right after it.
- In `HTGet` and `HTLineEdit`, Enter moves to the next field like Tab (Clipper READ style); a failing VALID keeps the focus.
- Text selection: Shift + arrows / Home / End selects in `HTGet`, `HTLineEdit` and `HTTextEdit`; Del and Backspace delete the selection, typing replaces it (picture literals of an `HTGet` stay). Clipboard: Ctrl+C / Ctrl+X / Ctrl+V and Ctrl+Ins / Shift+Ins; a plain Ins toggles insert mode.
- Window repaints are buffered (`DispBegin`/`DispEnd`) and a focus change repaints only the two affected controls, so clicks don't make the screen flicker.

**Unicode and East Asian text** — Chinese (traditional and simplified), Japanese and Korean can be typed with the Windows IME and are shown in every widget, as are Cyrillic, Greek and other scripts.

- `HTApplication():new()` switches the VM to the `UTF8EX` codepage when the application kept Harbour's default (`EN`). An application that selects its own codepage before that call keeps it; choose `UTF8EX` for CJK text.
- Data in an older codepage needs no conversion in your code: tell the RDD the table's codepage (`USE customers CODEPAGE "HR852"`, or `Set( _SET_DBCODEPAGE, "HR852" )` for all tables) and it translates on every read and write. The file stays in that codepage, so older programs can keep using it.
- A Chinese, Japanese or Korean character takes two screen cells, as in a terminal. Editors, GETs, labels, menus, window titles and HTBrowse columns measure text in cells, so the cursor, mouse clicks and columns stay aligned (`ht_strWidth()`, `ht_cellPadR()`, … in `src/HTCells.prg`).
- On Windows, gtwvt draws CJK characters through a fallback font. Windows lays out Korean Hangul by its own glyph width, so the cell after a Hangul character holds a zero width space instead of a space: Chinese, Japanese and Korean all line up on the same grid.
- The IME composition window and candidate list open at the text cursor. `ht_fullScreen( .F. )` before `ht_cuiSetupDisplay()` / `exec()` opens a maximized window instead of fullscreen, so the taskbar with the IME mode indicator stays visible (Alt+Enter still switches). Or keep fullscreen and show the indicator in the program: `ht_inputLanguage()` returns the input language and IME mode (`"EN"`, `"GU"`, `"ZH 中"`, `"JA あ"`, `"KO A"`, …), the `unicode` sample and CBro show it in their status bar.
- Multi-byte codepages such as `CP950` (Big5) keep their text through window moves and restores. Harbour's CP950 counts bytes, not characters, so for editing keep the VM in `UTF8EX` and open Big5 tables with `CODEPAGE "CP950"`.
- Indic scripts (Gujarati, Hindi and the other scripts of India, U+0900–U+0D7F): a syllable — a consonant with its vowel signs, or a conjunct joined by a virama — takes one cell per code point, so `Len()`, the cursor and the columns stay as they are. On Windows, gtwvt would draw a whole row with the glyphs' own widths and the rest of the row drifted off the grid; the window bridge draws these rows again, each syllable shaped (Nirmala UI font) and centered on its cells. On Linux (gtxwc) they are not shaped yet.
- `samples/unicode` shows labels, GETs, editors and a browse in Chinese, Japanese, Korean, Gujarati, Hindi, Cyrillic and Greek.
- On Linux, `gtxwc` draws with a single X font, and its default `fixed` has no Chinese, Japanese or Korean glyphs: they show as empty boxes (Cyrillic, Greek and accented Latin are fine). Install the "Unifont Cell" font once and every application picks it up by itself:

  ```bash
  sudo apt install xfonts-unifont pcf2bdf xfonts-utils python3
  sudo sh tools/unifont-cell.sh
  ```

  The script builds it from the installed GNU Unifont: the same glyphs, each advancing one cell, so the two-cell CJK characters line up on the grid.

**Themes** — every widget takes its colors from the `HTTheme` singleton when it paints. A theme is one color per category (`HT_CLR_WINDOW`, `HT_CLR_BROWSE_FOCUSED`, …) plus its palette: the 16 RGB colors that the color indexes 0–15 show on screen (gtwvt and gtxwc). So the same `"0/9"` is gray in one theme and dark slate in another.

| Theme | Look |
|-------|------|
| `Classic` (default) | gray windows, pastel blue title and highlight, white fields |
| `Blue` | the classic blue DOS look: white on blue, green browse with a red cursor |
| `Light` | Classic with a lighter palette |
| `Dark` | dark gray, blue highlight |
| `Amber` | for the night: warm amber on near black, little blue light |
| `HighContrast` | white and yellow on black |
| `Mono` | grays only |

The first five are the color schemes of Digi knjigovodstvo, palette included; `Blue` is its original look, still a favorite of many users.

```harbour
HTTheme():loadTheme( "Blue" )          // or loadBlue(), loadDark(), ...
HTApplication():repaintAll()           // show it on every window

// an own theme: start from a built-in one, change colors and palette, keep it
HTTheme():loadTheme( "Classic" )
HTTheme():setColor( HT_CLR_TITLEBAR, "15/1" )
HTTheme():setPaletteColor( 14, ht_rgb( 255, 220, 120 ) )
HTTheme():saveTheme( "My theme" )      // built-in themes stay as they are
```

`addTheme()`, `removeTheme()`, `themeNames()`, `themeColors()` and `themePalette()` manage own themes. `samples/theme_editor` edits the colors and the palette interactively, saves own themes and keeps them in `themes.json` for the next start.

**Pixel fonts and sprites** — text mode with an own character set, the way 8-bit home computers did it: every character an 8×8 square cell, sprites at U+E000…, all drawn as text.

- A `.glyphs` file holds the drawings (`#` = pixel, `.` = empty; wider sprites become several characters). `src/HTPixelFont.prg` reads and writes it and builds the fonts in Harbour, no external tools: a TrueType font for Windows (`ht_pixelFontTTF()`) and X11 bitmap fonts at 16–48 px for Linux (`ht_pixelFontX11()`).
- `ht_fontLoad()` makes the font usable for this program only (Windows: no installation; Linux: added to the X font path). `ht_keyDown( nVirtualKey )` reads keys held down — several at once, the same key codes on Windows and Linux — only while the program's window has the focus.
- `samples/fonteditor` draws the glyphs (mouse with drag, keyboard, preview, transforms, undo) and builds the fonts with F9; `tools/pixelfont.prg` does the build from the command line.
- `samples/game` is NEBULA RAID, a fixed-screen shooter on a 32×24 grid in its own font (Windows and Linux).

**Business widgets** — six controls for the screens of accounting and warehouse programs. They use the colors of the existing theme categories, so every theme (own ones too) fits them, and each one is covered by the headless tests.

- `HTTreeView` — a chart of accounts, folders, categories: `├── └── │` guides (ASCII where the codepage lacks them), `[+]` / `[-]`, Right / Left / Space / `*` to open and close, type a letter to jump, `userData` on every node.
- `HTSplitter` — two or more panes side by side (`HT_SPLIT_VERTICAL`) or stacked (`HT_SPLIT_HORIZONTAL`); drag the bar with the mouse or move it with the arrows, `setSizes()`, a minimum pane size; splitters nest.
- `HTTagInput` — removable chips `[Beograd ×]` for filters: Enter or comma adds, Backspace removes the last, a click on × removes that one, suggestions under the field (Latin finds Cyrillic).
- `HTMarkdownView` — help pages and README previews: headings, **bold**, *italic*, `code`, fenced blocks, lists, quotes, rules, tables and links (`onLink`), wrapped to the width.
- `HTCommandPalette` — type to find a command, Enter runs it (Ctrl+P in an editor). `addMenus( oMenuBar )` collects every action of a menu bar with its shortcut, so the menu and the palette stay one command list.
- `HTPropertyGrid` — a Name | Value inspector with an editor per type: text, number, logical, list, color, file (F4 → `onBrowse`), group headings, read-only rows, `onChanged( cName, xValue )`.

```harbour
oTree := HTTreeView():new( oWin )
oKasa := oTree:addNode( "20 Gotovina", NIL, "20" )
oTree:addNode( "200 Glavna kasa", oKasa, "200" )
oTree:onActivated := {| o | OpenAccount( o:userData ) }

oGrid := HTPropertyGrid():new( oWin )
oGrid:addGroup( "Document" )
oGrid:addProperty( "wh",   "Warehouse", HT_PROP_LIST, "Central", { "Central", "Retail" } )
oGrid:addProperty( "paid", "Paid",      HT_PROP_LOGICAL, .F. )
oGrid:onChanged := {| cName, x | Save( cName, x ) }

oPal := HTCommandPalette():new()
oPal:addMenus( oMenuBar )
oWin:onKey( K_CTRL_P, {|| oPal:exec() } )
```

`samples/business` puts all six on one screen; the API is in [docs/BUSINESS_WIDGETS.md](BUSINESS_WIDGETS.md).

**File dialog** — `HTFileDialog` opens and saves files and chooses folders. On the left a tree of the
folders (drives on Windows, `/` and the home folder on Linux), on the right the files of the folder in
columns (Name, Size, Date: click a title or Ctrl-F3..F6 to sort), the two as the panes of a splitter;
on the top the recent folders, below the name and the type (the filters).

- Enter opens a folder or takes a file, Backspace goes up, typing finds a name, Space / Ins mark several
  files, `*` inverts, Alt-H shows the hidden files.
- The name may be a file, a folder or a path (goes there) or a mask: `*.txt` filters the list.
- Save adds the extension of the type (`new` → `new.prg`) and asks before replacing a file.
- `setDirBlock( {| cDir, cMask | aDirectory }, "/", { "//server:2812/" } )` lists files from
  elsewhere — CBro shows the files of a LetoDB server through it.

```harbour
cFile  := ht_getOpenFileName( "Open", hb_cwd(), { { "Harbour", "*.prg;*.ch" }, "Tables (*.dbf)" } )
aFiles := ht_getOpenFileNames( "Add files", cDir, "*.prg;*.c" )
cFile  := ht_getSaveFileName( "Save as", cDir + "report.xlsx", "*.xlsx" )
cDir   := ht_getExistingDirectory( "Choose a folder", hb_cwd() )
```

`samples/filedialog` tries all four; CEdit, CNC, CuiBuilder and CBro choose their files with it.


## Requirements

The library needs only Harbour (core, no contribs, no `hbct`). Everything else the samples and CBro
use — the [XLSX class](https://github.com/digikv/xlsx) and the LetoDB/LetoDBf clients for CBro,
fonts, Linux packages — is listed in [docs/DEPENDENCIES.md](DEPENDENCIES.md). How to build the library, the samples and CBro: [docs/BUILD.md](BUILD.md).

- Harbour compiler
- GT driver: `gtxwc` on Linux, `gtwvt` on Windows (tests: `gttrm` / `-gtnul`)
  - Windows: borderless fullscreen with the Consolas font scaled to fill the screen (or a maximized window: `ht_fullScreen( .F. )`); mouse via a Win32 WndProc bridge. Pixel-font programs should be DPI aware (manifest, see `samples/game/nebula.rc`), or Windows stretches them at 125% / 150%.
  - Linux: an X11 window that starts with the requested grid (default 40×131) in the GT's own font; mouse via `Inkey()`. `gtxwc` cannot scale its font, so resizing or maximizing the window changes the grid instead: the `HTMainWindow` shell and its bottom status bar follow, floating windows keep their place. Platform code is selected with `#ifdef __PLATFORM__WINDOWS`.
  - `gtxwc` draws with X core fonts and stops with "Cannot load 'fixed' font" when they are missing — install them first (Debian/Ubuntu: `sudo apt install xfonts-base`). Building Harbour itself with `gtxwc` needs `libx11-dev`.
- Programs that call `ht_fontLoad()` / `ht_keyDown()` or use `HTImage` on Linux link Xlib (`{unix}-lX11` in their `hbmk.hbm`).
- Compiler flags: `-w3 -es2`

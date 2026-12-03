# Harbour-CUI Architecture & Design Philosophy

## Purpose & Philosophy

**Harbour-CUI** is a Character User Interface (CUI) framework built on top of the Harbour compiler. Beyond serving as a practical toolkit for business and database applications, this codebase is intended as a preserved reference of classic text-mode engineering—demonstrating how fast, ergonomic, and visually coherent user interfaces can be constructed purely out of character cells without external GUI dependencies.

In traditional xBase and Clipper applications, speed of data entry, keyboard-first navigation, and minimal resource usage were paramount. Harbour-CUI carries those principles forward while bridging them with modern expectations: overlapping windows, mouse interaction, theming, full Unicode/CJK cell alignment, and rich business widgets.

---

## 1. Zero-Dependency Core

A core design rule of Harbour-CUI is relying **exclusively on the Harbour core runtime and standard GT (General Terminal) drivers** (`gtwvt` on Windows, `gtxwc` on Linux), avoiding external libraries such as `hbct` or heavy third-party wrappers.

* **Portability:** Any system capable of building core Harbour can build the library and its tools.
* **Longevity:** Eliminating external dependencies ensures the code remains readable, self-contained, and compilable years from now.
* **Platform Isolation:** OS-specific enhancements are strictly isolated behind `#ifdef __PLATFORM__WINDOWS` / Unix guards while preserving a unified widget API.

---

## 2. SaveScreen Window Stack & Z-Order Composition

Unlike modern GUIs that rely on an OS window manager for every control or dialog, Harbour-CUI manages its own overlapping window hierarchy inside a single character grid (`src/HTWindow/HTWinApi.prg`).

```
+-------------------------------------------------------+
| HTMainWindow (Fullscreen / Maximized Shell + MenuBar) |
|  +-------------------------------------------------+  |
|  | HTDesktop (Workspace)                           |  |
|  |   +-------------------------+                   |  |
|  |   | Floating HTDialog (Z=1) |                   |  |
|  |   |   +-------------------------+               |  |
|  |   |   | Active HTDialog (Z=2)   |               |  |
|  |   |   | [Shadow]                |               |  |
|  |   +---+-------------------------+               |  |
|  +-------------------------------------------------+  |
| HTStatusBar                                           |
+-------------------------------------------------------+
```

* **Layered Off-Screen Painting:** Each window maintains its own `SaveScreen` buffer. A window obscured by other windows paints strictly into its own buffer and never bleeds through windows above it.
* **Z-Order Compositing:** When windows move, resize, raise, minimize, or maximize, the window manager recomposes the visible stack from bottom to top, dynamically recalculating drop shadows along the way.
* **Flicker-Free Updates:** Repaints are wrapped in `DispBegin()` / `DispEnd()` blocks. Focus transitions repaint only the previously focused and newly focused widgets rather than invalidating the entire screen.
* **Viewport Coordinate Remapping:** Through `cui_wFormat()` and viewport translation (`src/HTWindow/`), child widgets always paint using simple local `(0, 0)` coordinates regardless of where their parent window sits on the screen.

---

## 3. Event Loop & Input Handling

Input and scheduling are driven by `HTEventLoop` using a priority queue model (`docs/EVENT_SYSTEM.md`):

* **Unified Keyboard & Mouse Dispatch:** Keystrokes, mouse clicks, wheel events, and scheduled timers flow through a single deterministic loop.
* **Coalesced Mouse Tracking (Windows):** On Windows (`gtwvt`), a Win32 `WndProc` subclass intercepts and coalesces `WM_MOUSEMOVE` messages so dragging windows, resizing borders (`┘`), or moving splitters feels immediate and fluid without flooding the event queue.
* **Mouse Capture (`mouseDragWanted()`):** When a widget initiates a drag operation (such as moving a scrollbar thumb, splitter bar, or window title), it captures all subsequent mouse movement and release events even if the pointer leaves the widget's bounds.
* **Clipper-Style Data Entry:** Input widgets (`HTGet`, `HTLineEdit`) honor classic `PICTURE`, `VALID`, and `WHEN` clauses. Pressing `Enter` advances focus like `Tab`, while a failing `VALID` expression keeps focus on the field—preserving the muscle memory of high-speed accounting data entry.

---

## 4. Character Grid & Unicode / CJK Alignment

In a character-mode UI, every visual element must align to a strict `(row, col)` matrix. While ASCII and single-byte codepages map 1 byte to 1 screen cell, modern multilingual text breaks that assumption.

```
Grid Cells:  | 0 | 1 | 2 | 3 | 4 | 5 | 6 | 7 |
ASCII:       | H | e | l | l | o |   |   |   |  (1 char = 1 cell)
CJK / Wide:  | 中    | 文    | 测    | 试    |  (1 char = 2 cells)
```

* **Cell-Width Measurement (`src/HTCells.prg`):** Functions like `ht_strWidth()` and `ht_cellPadR()` calculate visual display width in terminal cells rather than byte or code-point length. East Asian (CJK) wide characters occupy two cells, ensuring cursors, mouse hit-testing, window titles, and `HTBrowse` columns stay strictly aligned.
* **Legacy Codepage Compatibility:** Applications running in `UTF8EX` can open legacy DBF tables in older encodings (e.g., `HR852`, `CP950`) via Harbour's RDD codepage translation without modifying the underlying database files.
* **Custom Pixel Fonts (`src/HTPixelFont.prg`):** For specialized visual modes or retro games (`samples/game`), Harbour-CUI can generate TrueType fonts (Windows) and X11 bitmap fonts (Linux) directly from `.glyphs` definitions, treating 8×8 character cells as programmable tiles and sprites.

---

## 5. Theme Engine & 16-Color Palette Control

Visual styling is centralized in the `HTTheme` singleton. Rather than hardcoding color pairs inside widgets, every control queries semantic color roles (`HT_CLR_WINDOW`, `HT_CLR_BROWSE_FOCUSED`, `HT_CLR_TITLEBAR`, etc.).

* **Dynamic RGB Palette Remapping:** Beyond assigning foreground/background color indexes (`0–15`), each theme redefines the underlying 16 RGB palette entries on `gtwvt` and `gtxwc`. This allows the same classic `"0/9"` attribute pair to render as soft gray in *Classic*, classic DOS cyan/blue in *Blue*, or low-blue-light amber on black in *Amber*.
* **User Customization:** Custom themes and palettes can be edited live (`samples/theme_editor`) and persisted to `themes.json`.

---

## 6. Domain-Specific Business Widgets

Harbour-CUI was shaped by real-world accounting and warehouse software requirements (*Digi knjigovodstvo*), resulting in specialized controls rarely found in generic TUI libraries:

* **`HTAmountEdit` & `HTCalculator`:** Formatted numeric input with live thousands grouping, range validation, and an inline tape calculator triggered directly from the field (`F4` or `=`).
* **`HTSearchBox` & `HTTagInput`:** Incremental search with multi-column dropdown results and transliteration support (Serbian Latin queries seamlessly match Cyrillic records).
* **`HTBrowse`:** A full-featured wrapper around Harbour's `TBrowse` supporting mouse scrolling, column resizing/sorting, and inline `PICTURE`-aware cell editing.
* **`HTCommandPalette`:** A keyboard-driven action launcher (`Ctrl+P`) that automatically indexes every `HTAction` registered in the application's `HTMenuBar`.

---

## 7. Ecosystem Tools as Reference Implementations

To validate the framework under real workloads, the repository includes four complete desktop-class applications built entirely with Harbour-CUI:

1. **`CBro` (`samples/cbro`):** An xBase database browser and file manager supporting DBF, LetoDB/LetoDBf, SQL, and Excel exports.
2. **`CEdit` (`samples/cedit`):** A multi-tab programmer's text editor with syntax highlighting and search/replace.
3. **`CNC` (`samples/cnc`):** A dual-pane orthodox file manager inspired by Norton Commander and Total Commander, including FTP support.
4. **`CuiBuilder` (`samples/cuibuilder`):** An integrated build system, visual dialog designer, and Clipper `.frm` report designer that generates clean Harbour-CUI source code.

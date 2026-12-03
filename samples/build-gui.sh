#!/bin/sh
# The samples as GUI programs (Linux) - the same sources, drawn by Harbour-GUI
# (SDL3 + Dear ImGui, https://github.com/digikv/Harbour-GUI) instead of in text mode.
#   ./build-gui.sh                      every sample
#   ./build-gui.sh hello showcase       these samples
#   ./build-gui.sh menu/menu_01         a folder with more programs: folder/program
# The result is g<name> next to the sample (showcase/gshowcase); the objects go to
# .hbmk/gui in the sample's folder. The applications (cbro cnc cedit cuibuilder) have
# a build-gui.sh of their own (gbro gnc gdit guibuilder).
#
# HBMK2  hbmk2 to use (default: hbmk2 in the PATH, else /opt/harbour-core/bin/linux/gcc/hbmk2)
# HBGUI  the Harbour-GUI folder (default: ../../Harbour-GUI or Harbour-GUI-main, next to Harbour-CUI)
cd "$(dirname "$0")" || exit 1

if [ -z "$HBMK2" ]; then
    if command -v hbmk2 >/dev/null 2>&1; then
        HBMK2=hbmk2
    else
        HBMK2=/opt/harbour-core/bin/linux/gcc/hbmk2
    fi
fi
if ! command -v "$HBMK2" >/dev/null 2>&1; then
    echo "Harbour was not found ($HBMK2). Tell where it is:"
    echo "    HBMK2=/path/to/hbmk2 ./build-gui.sh"
    exit 1
fi
[ -n "$HBGUI" ] || HBGUI="$(cd .. && pwd)/../Harbour-GUI"
# GitHub's zip unpacks as Harbour-GUI-main
[ -f "$HBGUI/hbimgui.hbc" ] || [ ! -f "$HBGUI-main/hbimgui.hbc" ] || HBGUI="$HBGUI-main"
if [ ! -f "$HBGUI/hbimgui.hbc" ]; then
    echo "Harbour-GUI was not found: $HBGUI"
    echo "git clone https://github.com/digikv/Harbour-GUI next to the Harbour-CUI folder,"
    echo "or tell where it is:   HBGUI=/path/to/Harbour-GUI ./build-gui.sh"
    exit 1
fi
if [ ! -f /usr/include/X11/Xlib.h ]; then
    echo "The X11 development files are missing: sudo apt install libx11-dev"
    exit 1
fi

if ! ls ../lib/linux/*/libhbcui.a >/dev/null 2>&1; then
    echo "=== Harbour-CUI library"
    ( cd .. && "$HBMK2" hbcui.hbp ) || { echo "The library was not built - see the messages above."; exit 1; }
fi

LIST="$*"
[ -n "$LIST" ] || LIST="amount browse business charts color/color_01 color/color_02 controls datepicker dialog editor filedialog fonteditor game/nebula get grid_layout hbox_layout hello helpline hexview layout logview menu/menu menu/menu_01 progress searchbox showcase sidebar tasks theme theme_editor toast unicode window/window_01 wizard"
FAILED=
for s in $LIST; do
    d=${s%%/*}
    f=${s##*/}
    if [ ! -f "$d/$f.prg" ]; then
        echo "No sample $d/$f.prg"
        FAILED="$FAILED $s"
        continue
    fi
    echo "=== g$f"
    mkdir -p "$d/.hbmk/gui/g$f"
    ( cd "$d" && "$HBMK2" "$f.prg" hbmk.hbm "$HBGUI/hbimgui.hbc" -gtnul "-og$f" "-workdir=.hbmk/gui/g$f" -q0 ) || FAILED="$FAILED $s"
done
if [ -n "$FAILED" ]; then
    echo "Not built:$FAILED - see the messages above."
    exit 1
fi
echo "Done."

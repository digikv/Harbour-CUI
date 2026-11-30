#!/bin/sh
# gbro: CBro as a GUI program (Linux) - the same sources, drawn by Harbour-GUI
# (SDL3 + Dear ImGui, https://github.com/digikv/Harbour-GUI) instead of in text mode.
#   ./build-gui.sh              LetoDBf client (default)
#   ./build-gui.sh letodb       LetoDB client
#   ./build-gui.sh commercial   without the Harbour compiler (as build.bat commercial)
#   ./build-gui.sh all ...      the Harbour-CUI library again first
# The XLSX / DOCX classes are taken from ../../../xlsx, ../../../docx when they are there.
# The result is ./gbro next to ./cbro; the objects go to .hbmk/gui (apart from the text
# mode build's).
#
# HBMK2  hbmk2 to use (default: hbmk2 in the PATH, else /opt/harbour-core/bin/linux/gcc/hbmk2)
# HBGUI  the Harbour-GUI folder (default: ../../../Harbour-GUI or Harbour-GUI-main, next to Harbour-CUI)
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
[ -n "$HBGUI" ] || HBGUI="$(cd ../.. && pwd)/../Harbour-GUI"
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

ALL=no
OPT=
if [ "$1" = "all" ]; then
    ALL=yes
    shift
fi
if [ "$1" = "commercial" ]; then
    OPT="$OPT -env:CBRO_NOCOMPILER=yes"
    shift
fi
if [ "$1" = "letodb" ]; then
    OPT="$OPT -env:CBRO_LETODB=yes"
    shift
fi
if [ $ALL = yes ] || ! ls ../../lib/linux/*/libhbtui.a >/dev/null 2>&1; then
    echo "=== Harbour-CUI library"
    ( cd ../.. && "$HBMK2" hbtui.hbp ) || { echo "The library was not built - see the messages above."; exit 1; }
fi

mkdir -p .hbmk/gui/gbro
echo "=== gbro"
"$HBMK2" cbro.hbp "$HBGUI/hbimgui.hbc" -gtnul -ogbro -workdir=.hbmk/gui/gbro $OPT "$@" || { echo "gbro was not built - see the messages above."; exit 1; }
echo "Done: ./gbro"

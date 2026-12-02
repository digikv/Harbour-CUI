#!/bin/sh
# Go sample build (Linux / macOS) - README.md in this folder
#   ./build.sh        hbgo and hbnn (what changed in them), the Harbour-CUI library when it is
#                     not built yet, then ./go
#   ./build.sh all    the Harbour-CUI library again too
# It needs hbgo and hbnn cloned NEXT TO Harbour-CUI (the same parent folder):
#   git clone https://github.com/digikv/hbgo
#   git clone https://github.com/digikv/hbnn
# HBMK2  hbmk2 to use (default: the one in the PATH)
cd "$(dirname "$0")" || exit 1
HBMK2=${HBMK2:-hbmk2}
if ! command -v "$HBMK2" >/dev/null 2>&1; then
   echo "Harbour was not found: $HBMK2 - put its bin folder in the PATH or set HBMK2=/path/to/hbmk2"
   exit 1
fi
ALL=
[ "$1" = "all" ] && ALL=1

if [ ! -f ../../../hbgo/hbgo.hbp ] || [ ! -f ../../../hbnn/hbnn.hbp ]; then
   echo "The Go sample needs two libraries cloned next to Harbour-CUI:"
   echo "   cd \"$(cd ../../.. && pwd)\""
   echo "   git clone https://github.com/digikv/hbgo"
   echo "   git clone https://github.com/digikv/hbnn"
   echo "then run ./build.sh again."
   exit 1
fi

# lib <folder> <name>: builds lib<name>.a (-inc in its .hbp: only what changed, e.g. after a git pull)
lib() {
   echo "=== $2"
   ( cd "$1" && "$HBMK2" "$2.hbp" ) || { echo "$2 was not built - see the messages above."; exit 1; }
}
lib ../../../hbgo hbgo || exit 1
lib ../../../hbnn hbnn || exit 1

if [ -n "$ALL" ] || ! ls ../../lib/*/*/libhbtui.a >/dev/null 2>&1; then
   echo "=== Harbour-CUI library"
   ( cd ../.. && "$HBMK2" hbtui.hbp ) || { echo "The Harbour-CUI library was not built - see the messages above."; exit 1; }
fi

echo "=== go"
"$HBMK2" go.hbp || { echo "go was not built - see the messages above."; exit 1; }
echo "Done: ./go"

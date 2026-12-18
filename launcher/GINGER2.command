#!/bin/bash
# GINGER2 launcher for macOS (double-click in Finder)
HERE="$(cd "$(dirname "$0")" && pwd)"
. "$HERE/helpers/find_rscript.sh"
exec "$RSCRIPT" "$HERE/launch_GINGER2.R"

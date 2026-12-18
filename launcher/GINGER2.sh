#!/bin/bash
# GINGER2 launcher for Linux
HERE="$(cd "$(dirname "$0")" && pwd)"
. "$HERE/helpers/find_rscript.sh"
exec "$RSCRIPT" "$HERE/launch_GINGER2.R"

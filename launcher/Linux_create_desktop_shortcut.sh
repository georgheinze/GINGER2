#!/bin/bash
# Creates a GINGER2 desktop entry (application menu and desktop) with the Ginger icon.
HERE="$(cd "$(dirname "$0")" && pwd)"
chmod +x "$HERE/GINGER2.sh"
ENTRY="[Desktop Entry]
Type=Application
Name=GINGER2
Comment=Guidance IN sample size for designing multiGroup ExpeRiments, Version 2
Exec=\"$HERE/GINGER2.sh\"
Icon=$HERE/icons/GINGER2.png
Terminal=false
Categories=Science;Education;"
mkdir -p "$HOME/.local/share/applications"
printf '%s\n' "$ENTRY" > "$HOME/.local/share/applications/GINGER2.desktop"
DESK="$(xdg-user-dir DESKTOP 2>/dev/null || echo "$HOME/Desktop")"
if [ -d "$DESK" ]; then
  printf '%s\n' "$ENTRY" > "$DESK/GINGER2.desktop"
  chmod +x "$DESK/GINGER2.desktop"
  gio set "$DESK/GINGER2.desktop" metadata::trusted true 2>/dev/null
  echo "Created $DESK/GINGER2.desktop"
fi
echo "Created $HOME/.local/share/applications/GINGER2.desktop"

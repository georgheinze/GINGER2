#!/bin/bash
# Creates GINGER2.app (with the Ginger icon) on the desktop and in ~/Applications.
HERE="$(cd "$(dirname "$0")" && pwd)"
xattr -dr com.apple.quarantine "$HERE/.." 2>/dev/null
chmod +x "$HERE"/*.command "$HERE"/*.sh 2>/dev/null
for DEST in "$HOME/Desktop" "$HOME/Applications"; do
  mkdir -p "$DEST"
  APP="$DEST/GINGER2.app"
  rm -rf "$APP"
  mkdir -p "$APP/Contents/MacOS" "$APP/Contents/Resources"
  cp "$HERE/icons/GINGER2.icns" "$APP/Contents/Resources/GINGER2.icns"
  cat > "$APP/Contents/Info.plist" <<PLIST
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0"><dict>
  <key>CFBundleName</key><string>GINGER2</string>
  <key>CFBundleDisplayName</key><string>GINGER2</string>
  <key>CFBundleIdentifier</key><string>at.meduniwien.clinicalbiometrics.ginger2</string>
  <key>CFBundleExecutable</key><string>GINGER2</string>
  <key>CFBundleIconFile</key><string>GINGER2</string>
  <key>CFBundlePackageType</key><string>APPL</string>
  <key>CFBundleVersion</key><string>2.0</string>
</dict></plist>
PLIST
  cat > "$APP/Contents/MacOS/GINGER2" <<SCRIPT
#!/bin/bash
. "$HERE/helpers/find_rscript.sh" || exit 1
exec "\$RSCRIPT" "$HERE/launch_GINGER2.R" >> "\$HOME/Library/Logs/GINGER2.log" 2>&1
SCRIPT
  chmod +x "$APP/Contents/MacOS/GINGER2"
  touch "$APP"
  echo "Created $APP"
done
echo "Done. Note: the app refers to this launcher folder, so do not move it afterwards"
echo "(or run this script again after moving it)."

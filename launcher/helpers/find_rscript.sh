# sourced by the macOS/Linux launchers: sets RSCRIPT (Finder/desktop starts have a short PATH)
RSCRIPT="$(command -v Rscript 2>/dev/null)"
for c in /usr/local/bin/Rscript /opt/homebrew/bin/Rscript \
         /Library/Frameworks/R.framework/Resources/bin/Rscript /usr/bin/Rscript; do
  [ -z "$RSCRIPT" ] && [ -x "$c" ] && RSCRIPT="$c"
done
if [ -z "$RSCRIPT" ]; then
  echo "R was not found on this computer. Please install R from https://cran.r-project.org/"
  exit 1
fi

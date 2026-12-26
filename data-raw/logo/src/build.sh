#!/usr/bin/env bash
# Rebuild the shinytangle logos: SVGs, PNGs and the icon. Needs python3 and rsvg-convert.
#   bash src/build.sh
set -euo pipefail
cd "$(dirname "$0")/.."

python3 src/gen-logos.py
for t in light dark; do
  rsvg-convert -w 1200 "shinytangle-logo-$t-static.svg" -o "shinytangle-logo-$t-static.png"
done
if [ -e ../shinytauri/src/check.sh ]; then bash ../shinytauri/src/check.sh shinytangle; fi

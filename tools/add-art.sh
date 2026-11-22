#!/usr/bin/env bash
# Prepare a piece of art for the site's plates (see Site/Art.lean):
#
#   tools/add-art.sh <slug> <downloaded image>
#
# (CROP=<geometry> overrides the automatic crop) writes static/art/<slug>.jpg (the scan) and static/art/<slug>-dither.png
# (the 1-bit version shown at rest), and prints the width and height lines
# for content/art/<slug>.md, which holds the rest: title, artist, year,
# source, alt. Needs ImageMagick 7 (`magick`). The files are committed, so
# the build itself doesn't need it.
set -euo pipefail

if [ $# -ne 2 ]; then
  echo "usage: $0 <slug> <image>" >&2
  exit 2
fi
slug=$1
src=$2
case $slug in
  *[!a-z0-9-]* | "") echo "slug must be a-z, 0-9 and -" >&2; exit 2 ;;
esac

root=$(cd "$(dirname "$0")/.." && pwd)
out=$root/static/art
mkdir -p "$out"

# where the image is on the sheet: its bounding box on a grey, blurred,
# thresholded copy, which paper texture, plate marks and specks don't reach
# (a fixed `crop` geometry, e.g. 900x700+40+60, can be given instead)
box=${CROP:-$(magick "$src" -colorspace Gray -normalize -level 10%,80% \
  -blur 0x4 -threshold 70% -negate -morphology Erode Disk:3 -negate \
  -format '%@' info:)}

# the scan: cropped to that box, 1280px on its long side (sharp on a 480px plate
# at 2x and up), progressive, no metadata
magick "$src" -crop "$box" +repage -resize '1280x1280>' -strip \
  -quality 82 -interlace Plane "$out/$slug.jpg"

# the dither: grey, the paper lifted to white (or its tone would dither into
# a haze), 240px wide (shown at 2x on a 480px plate, so its pixels show),
# 4x4 Bayer, 1-bit
magick "$out/$slug.jpg" -resize 240x -colorspace Gray -normalize \
  -level 8%,82% -ordered-dither o4x4 -type bilevel -strip "$out/$slug-dither.png"

# the plate's shape comes from the dither
magick identify -format 'width: %w\nheight: %h\n' "$out/$slug-dither.png"

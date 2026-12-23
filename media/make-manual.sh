#!/bin/sh
# Makes MOTHFORM-manual.pdf from manual.tex.
# Needs: lualatex, python3 with cairo and fonttools, ImageMagick, and the font "Baloo 2".
# If the program looks different now, run  sbcl --load film.lisp  first for new pictures.
set -e
cd "$(dirname "$0")"
mkdir -p clips
[ clips/icon.png -nt ../mothform.svg ] || magick -background none ../mothform.svg -resize 660x clips/icon.png
python3 friends.py
font=$(fc-list "Baloo 2" file | head -1 | sed 's/: *$//')
[ -n "$font" ] || { echo "Please install the font Baloo 2"; exit 1; }
# LaTeX draws a font with adjustable weight badly, so cut the two weights we use
for one in text=450 bold=700; do
    python3 -m fontTools.varLib.instancer -q "$font" "wght=${one#*=}" -o "clips/${one%=*}.ttf"
done
lualatex -interaction=nonstopmode -halt-on-error -output-directory=clips -jobname=manual \
    "\\def\\version{version 0.1}\\input{manual.tex}" > clips/manual-log.txt ||
    { grep -A4 '^!' clips/manual-log.txt; exit 1; }
cp clips/manual.pdf ../MOTHFORM-manual.pdf
echo "Done: MOTHFORM-manual.pdf"

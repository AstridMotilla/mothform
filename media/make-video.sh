#!/bin/sh
# Makes MOTHFORM-video.mp4: films the program, makes the music, draws the video.
# Needs: sbcl with Quicklisp, python3 with cairo, numpy and fonttools, ffmpeg, ImageMagick,
# and the fonts "Baloo 2" and "DejaVu Sans Mono". Add  --keep-film  to use the clips of the last time.
set -e
cd "$(dirname "$0")"
mkdir -p clips
if [ "$1" != "--keep-film" ]; then
    sbcl --noinform --no-userinit --disable-debugger --load film.lisp < /dev/null
fi
[ clips/icon.png -nt ../mothform.svg ] || magick -background none ../mothform.svg -resize 660x clips/icon.png
python3 music.py clips clips/music.wav
python3 video.py clips ../MOTHFORM-video.mp4 clips/music.wav

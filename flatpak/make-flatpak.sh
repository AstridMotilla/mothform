#!/bin/sh
# Makes MOTHFORM.flatpak, one file that others can double-click to install.
# Needs: sbcl with Quicklisp, and the builder:
#   flatpak install --user flathub org.flatpak.Builder
set -e
cd "$(dirname "$0")"
id=xyz.geometridae.mothform
work="${XDG_CACHE_HOME:-$HOME/.cache}/mothform-flatpak"
mkdir -p "$work"

if [ ! -f lisp-libraries/bundle.lisp ]; then
    echo "Gathering the Lisp libraries..."
    sbcl --non-interactive --no-userinit --load ~/quicklisp/setup.lisp \
         --eval '(asdf:load-asd (truename "../kons-9.asd"))' \
         --eval '(ql:bundle-systems (asdf:system-depends-on (asdf:find-system "kons-9")) :to "lisp-libraries/")' >/dev/null
fi

flatpak run org.flatpak.Builder --user --force-clean --disable-rofiles-fuse \
    --state-dir="$work/state" --repo="$work/repo" "$work/build" "$id.yml"
flatpak build-bundle "$work/repo" ../MOTHFORM.flatpak "$id" \
    --runtime-repo=https://dl.flathub.org/repo/flathub.flatpakrepo
echo "Done: MOTHFORM.flatpak"

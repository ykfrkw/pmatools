#!/bin/sh
# Builds manuscript.pdf for medRxiv from manuscript.md.
# Requires pandoc (3.x) and a TeX distribution with xelatex (TinyTeX works).
# Run from the repository root: sh paper/medrxiv/build.sh
set -eu
cd "$(dirname "$0")"
ENGINE=$(command -v xelatex || echo "$HOME/Library/TinyTeX/bin/universal-darwin/xelatex")
# Word counts: main text = Introduction to Conclusions; abstract = its section.
MAIN_WORDS=$(awk '/^# Introduction/{f=1} /^# Declarations/{f=0} f' manuscript.md | pandoc -f markdown -t plain | wc -w | tr -d ' ')
ABSTRACT_WORDS=$(awk '/^# Abstract/{f=1;next} /^\*\*Keywords/{f=0} f' manuscript.md | pandoc -f markdown -t plain | wc -w | tr -d ' ')
# Optional: CORRESPONDING_EMAIL_FILE names a file OUTSIDE the repository holding the
# corresponding author's e-mail address on one line. The committed title page only
# carries the placeholder, so the address never reaches GitHub.
EMAIL=$(if [ -n "${CORRESPONDING_EMAIL_FILE:-}" ]; then head -n 1 "$CORRESPONDING_EMAIL_FILE"; else echo "[corresponding-author-email]"; fi)
sed -e "s/WORDCOUNT/$MAIN_WORDS/" -e "s/ABSTRACTCOUNT/$ABSTRACT_WORDS/" \
    -e "s|\[corresponding-author-email\]|$EMAIL|" tex/titlepage.tex > tex/titlepage.built.tex
pandoc manuscript.md \
  --citeproc \
  --pdf-engine="$ENGINE" \
  -V papersize=a4 -V geometry:margin=2.5cm -V fontsize=11pt \
  -V mainfont="Times New Roman" -V sansfont="Helvetica" -V monofont="Menlo" \
  -V colorlinks=true -V linkcolor=black -V urlcolor=blue \
  -M author-meta="Yuki Furukawa" \
  -H tex/header.tex -B tex/titlepage.built.tex \
  -o "${OUTPUT_PDF:-manuscript.pdf}"
rm tex/titlepage.built.tex
echo "manuscript.pdf built (main text $MAIN_WORDS words, abstract $ABSTRACT_WORDS words)"

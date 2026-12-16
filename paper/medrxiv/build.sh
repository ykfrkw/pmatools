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
sed -e "s/WORDCOUNT/$MAIN_WORDS/" -e "s/ABSTRACTCOUNT/$ABSTRACT_WORDS/" tex/titlepage.tex > tex/titlepage.built.tex
pandoc manuscript.md \
  --citeproc \
  --pdf-engine="$ENGINE" \
  -V papersize=a4 -V geometry:margin=2.5cm -V fontsize=11pt \
  -V mainfont="Times New Roman" -V sansfont="Helvetica" -V monofont="Menlo" \
  -V colorlinks=true -V linkcolor=black -V urlcolor=blue \
  -M author-meta="Yuki Furukawa" \
  -H tex/header.tex -B tex/titlepage.built.tex \
  -o manuscript.pdf
rm tex/titlepage.built.tex
echo "manuscript.pdf built (main text $MAIN_WORDS words, abstract $ABSTRACT_WORDS words)"

#!/usr/bin/env bash
# Compile the report with pdflatex + biber (biblatex backend).
# Usage: ./build.sh [main.tex]   (defaults to report.tex)
set -euo pipefail

cd "$(dirname "$0")"

MAIN="${1:-report}"
JOB="${MAIN%.tex}"

pdflatex -interaction=nonstopmode -halt-on-error "$JOB.tex"
biber "$JOB"
pdflatex -interaction=nonstopmode -halt-on-error "$JOB.tex"
pdflatex -interaction=nonstopmode -halt-on-error "$JOB.tex"

echo "Done: $JOB.pdf"

#!/usr/bin/env bash
# Індивідуальне завдання і календарний план окремим PDF (task_and_schedule.pdf) без окремого .tex.
# Використання: scripts/task_pdf.sh
set -euo pipefail
cd "$(dirname "$0")/.."
build_dir=$(mktemp -d)
trap 'rm -rf "$build_dir"' EXIT
xelatex -interaction=nonstopmode -halt-on-error -output-directory="$build_dir" -jobname=task_and_schedule \
  '\documentclass[14pt,a4paper]{extreport}\input{config/config}\input{config/macros}\input{config/info}\begin{document}\pagenumbering{gobble}\input{templates/individual_task}\input{templates/schedule}\end{document}' >/dev/null
cp "$build_dir/task_and_schedule.pdf" task_and_schedule.pdf
echo "task_and_schedule.pdf: $(pdfinfo task_and_schedule.pdf | awk '/Pages/ {print $2}') pages"

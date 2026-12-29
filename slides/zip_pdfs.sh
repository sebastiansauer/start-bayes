#!/usr/bin/env bash
# Packt die PDFs aller Foliendecks in slides/start-bayes-folien.zip
# (Download-Button im Abschnitt "Folien" von 0100-orga.qmd). Wird von
# publish-all.sh nach dem PDF-Export aufgerufen.
#
# Massgeblich sind die Quellen slides/*.qmd: Fehlt zu einem Deck das PDF,
# bricht das Skript ab, statt ein unvollstaendiges ZIP zu veroeffentlichen.
# Im ZIP heisst index.pdf "0100-einfuehrung.pdf".
#
# Option --check: nur pruefen, ob alle PDFs da sind (kein ZIP).
set -euo pipefail

cd "$(dirname "$0")"
ZIP="start-bayes-folien.zip"

missing=0
for qmd in *.qmd; do
  if [[ ! -f "${qmd%.qmd}.pdf" ]]; then
    echo "FEHLT: slides/${qmd%.qmd}.pdf (erzeugen mit slides/export_pdf.sh)" >&2
    missing=1
  fi
done
if (( missing )); then exit 1; fi
if [[ "${1:-}" == "--check" ]]; then exit 0; fi

tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
mkdir "$tmp/start-bayes-folien"
for qmd in *.qmd; do
  deck="${qmd%.qmd}"
  name="$deck"
  if [[ "$deck" == "index" ]]; then name="0100-einfuehrung"; fi
  cp "$deck.pdf" "$tmp/start-bayes-folien/$name.pdf"
done
(cd "$tmp" && zip -qr "$ZIP" start-bayes-folien)
mv "$tmp/$ZIP" "$ZIP"
echo "slides/$ZIP: $(ls "$tmp/start-bayes-folien" | wc -l) PDFs, $(du -h "$ZIP" | cut -f1)"

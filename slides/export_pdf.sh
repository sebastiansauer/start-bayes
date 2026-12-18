#!/usr/bin/env bash
# Erzeugt aus jedem gerenderten HTML-Foliensatz in slides/ ein PDF
# (slides/<kapitel>.pdf) via decktape. Manuell auszufuehren, sobald sich ein
# Foliensatz inhaltlich geaendert hat (nicht Teil von render.R).
#
# WICHTIG: Die PDFs muessen in slides/ (neben den .qmd/.html-Quellen)
# liegen, nicht in docs/slides/ -- publish-all.sh spiegelt slides/ per
# "rsync --delete" nach docs/slides/ und wuerde dort direkt abgelegte
# PDFs beim naechsten Publish-Lauf wieder loeschen.
#
# Voraussetzung: slides/*.html ist aktuell (vorher ggf. "quarto render"
# in slides/ laufen lassen).
set -euo pipefail

cd "$(dirname "$0")/.."
SLIDES_DIR="slides"
PORT=8743

decks=(
  0200-zielarten
  0250-inferenz
  0300-Wskt
  0350-wskt2
  0400-Verteilungen
  0500-Globusversuch
  0600-Post
  0800-gauss
  0900-lineare-modelle
  1000-metrische-AV
  1050-Schaetzen-Testen
  1070-logistische-regression
  1150-konfundierung
  1180-kausalatome
  1200-abschluss
)

# Server-Wurzel ist das Repo-Wurzelverzeichnis, NICHT slides/: Die Decks
# referenzieren Bilder relativ per "../img/..." bzw. "../<kapitel>_files/...".
# Mit slides/ als Wurzel waeren diese Pfade nicht erreichbar (404), und die
# PDFs enthielten keine Bilder.
# setsid: eigene Prozessgruppe, damit der trap den eigentlichen http-server
# (Kindprozess von npx) mit beendet -- "kill $SERVER_PID" allein traefe nur
# npx und liesse einen verwaisten Server auf dem Port zurueck.
setsid npx --yes http-server . -p "$PORT" -s &
SERVER_PID=$!
trap 'kill -- -"$SERVER_PID" 2>/dev/null || true' EXIT

sleep 2

# Laeuft auf dem Port schon ein anderer Server (z. B. Rest eines frueheren
# Laufs), beendet sich unserer sofort -- dann wuerde decktape still von einem
# womoeglich falschen Verzeichnis lesen. Daher abbrechen.
if ! kill -0 "$SERVER_PID" 2>/dev/null; then
  echo "FEHLER: Webserver auf Port $PORT konnte nicht starten (Port belegt?)." >&2
  echo "Belegenden Prozess anzeigen: ss -ltnp | grep $PORT" >&2
  exit 1
fi

i=0
for deck in "${decks[@]}"; do
  i=$((i + 1))
  echo "=== [$i/${#decks[@]}] $deck ==="
  # --chrome-arg=--no-sandbox: das gebuendelte Puppeteer-Chromium startet in
  # dieser Umgebung sonst mit "No usable sandbox!" (FATAL) ab.
  npx --yes decktape --chrome-arg=--no-sandbox reveal \
    "http://localhost:${PORT}/${SLIDES_DIR}/${deck}.html" "${SLIDES_DIR}/${deck}.pdf"
done

#!/usr/bin/env bash
#
# build.sh — compile elm-racing to a standalone HTML file with the elm-lang CLI.
#
# The elm.sh wrapper chdirs to the elm-lang repo root before running, so every path passed to
# `make` is absolute (computed after we cd into this script's own directory).
#
#   ELM=../../elm.sh ./build.sh
#
set -euo pipefail
cd "$(dirname "$0")"

ELM="${ELM:-elm}"
OUT="build"
P="$(pwd)"

mkdir -p "$OUT"
echo "Compiling elm-racing with: $ELM"
$ELM make "$P/src/Racing/Main.elm" --project="$P/elm.json" --optimize -o "$P/$OUT/racing.html"

# The compiler owns the output's <head> (just charset + title), so we post-process it: inject a
# responsive viewport meta, title, and inline src/app.css as <style id="rc-app-css">.
# NOTE: perl uses -0777 (slurp whole file), NOT -0, so any NUL byte in the runtime is preserved.
HTML="$P/$OUT/racing.html"
CSSFILE="$P/src/app.css" perl -0777 -pi -e '
  if (index($_, q{name="viewport"}) < 0) {
    s#<meta charset="utf-8">#<meta charset="utf-8"><meta name="viewport" content="width=device-width, initial-scale=1, viewport-fit=cover">#;
  }
  s#<title>[^<]*</title>#<title>Elm Racing 2D</title>#;
  if (index($_, q{id="rc-app-css"}) < 0) {
    open(my $f, "<", $ENV{CSSFILE}) or die "no app.css: $!";
    local $/; my $css = <$f>; close($f);
    s#</head>#"<style id=\"rc-app-css\">".$css."</style></head>"#e;
  }
' "$HTML"
echo "Done -> $OUT/racing.html"

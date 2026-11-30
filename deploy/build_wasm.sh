#!/usr/bin/env bash
# ---------------------------------------------------------------------------
# Derive the browser-only (shinylive) build from the server bundle.
#
# A shinylive app runs entirely in the visitor's browser, which means its code
# and its data are downloaded to that browser. A password check inside it could
# simply be read out of the source, so the login layer is REMOVED here rather
# than left in place giving a false impression of access control.
#
# Run deploy/build_bundle.sh first.
# ---------------------------------------------------------------------------
set -euo pipefail
BASE="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
SRC="$BASE/deploy/mdictearly-survey"; OUT="$BASE/deploy/mdictearly-wasm"
[ -f "$SRC/app.R" ] || { echo "run deploy/build_bundle.sh first" >&2; exit 1; }

rm -rf "$OUT"; mkdir -p "$OUT"
cp -R "$SRC/R" "$SRC/data" "$SRC/inst" "$OUT/"

python3 - "$SRC" "$OUT" <<'PY'
import io, sys
src, out = sys.argv[1], sys.argv[2]
s = io.open(src + "/app.R", encoding="utf-8").read()
s = s.replace("; library(shinymanager)", "")
s = s.replace('source("dbkey.R")                    # defines CRED_DB and DB_KEY (not in version control)\n', "")
i = s.find("# --- password gate")
assert i > 0, "password gate not found - build_bundle.sh changed shape"
s = s[:i] + "shinyApp(ui, server)\n"
s = s.replace('tags$b(" Prototype - MDICT26 \'Beyond CTCAE\' working group.")',
              'tags$b(" Prototype - MDICT26 \'Beyond CTCAE\' working group."),'
              'tags$span(style="color:#7a4a12;"," Runs entirely in your browser; nothing is uploaded.")')
io.open(out + "/app.R", "w", encoding="utf-8").write(s)
PY

if grep -q "shinymanager\|secure_app\|dbkey" "$OUT/app.R"; then
  echo "ERROR: login layer still present in the public build" >&2; exit 1
fi
echo "wasm build ready at deploy/mdictearly-wasm (no login layer, synthetic data only)"

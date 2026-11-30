#!/usr/bin/env bash
# ---------------------------------------------------------------------------
# Build a self-contained, password-gated Shiny bundle for the MDICT26 survey.
#
# The bundle contains ONLY: the mdictearly R source, the SYNTHETIC ae_example data,
# the app, and the encrypted credentials DB. It can never carry real trial
# data, because nothing outside those paths is copied.
#
# Usage:  bash deploy/build_bundle.sh
# ---------------------------------------------------------------------------
set -euo pipefail
BASE="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
OUT="$BASE/deploy/mdictearly-survey"

rm -rf "$OUT"; mkdir -p "$OUT/R" "$OUT/data" "$OUT/inst/extdata"
cp "$BASE"/R/*.R               "$OUT/R/"
cp "$BASE"/data/ae_example.rda "$OUT/data/"
# irae_terms() falls back to inst/extdata when the package is not installed,
# and this bundle sources R/ rather than installing. Without this the
# "Immune-related preset" option errors at runtime.
cp "$BASE"/inst/extdata/*.csv  "$OUT/inst/extdata/"

python3 - "$BASE" "$OUT" <<'PY'
import io, re, sys
base, out = sys.argv[1], sys.argv[2]
s = io.open(base + "/inst/shiny/app.R", encoding="utf-8").read()

# 1. no package install on the host: source the R files, load the synthetic data
old_head = """library(shiny); library(ggplot2); library(dplyr)
if (!requireNamespace("mdictearly", quietly = TRUE)) pkgload::load_all(file.path("..",".."), quiet = TRUE)
library(mdictearly)"""
new_head = """library(shiny); library(ggplot2); library(dplyr); library(shinymanager)
# Self-contained build: no package installation needed on the host.
for (f in list.files("R", pattern = "[.]R$", full.names = TRUE)) source(f, local = FALSE)
load("data/ae_example.rda")          # SYNTHETIC data only - see data-raw/make_synthetic.R
source("dbkey.R")                    # defines CRED_DB and DB_KEY (not in version control)"""
assert old_head in s, "header not found - app.R changed shape"
s = s.replace(old_head, new_head)

# 2. sourced, not namespaced: drop the mdictearly:: prefixes
s = re.sub(r"\bmdictearly::", "", s)

# 3. hosted build: no upload. Respondents must not put real trial data on a
#    public server, and 76% of them said local execution matters.
s = s.replace(
'''      radioButtons("src", NULL, c("Bundled synthetic example"="example","Upload my own CSVs"="upload")),
      conditionalPanel("input.src=='upload'",
        fileInput("ae_file","AE-level CSV", accept=".csv"),
        fileInput("pt_file","Patient-level CSV (optional)", accept=".csv")),''',
'''      tags$div(style="font-size:13px;color:#3a3a3a;",
        tags$b("Bundled synthetic example trial."), br(),
        "122 patients, 6 dose levels. Fully simulated - not from any real trial."),
      tags$div(style="margin-top:8px;padding:7px 9px;background:#fdf4e6;font-size:12px;color:#7a4a12;",
        "Upload is disabled on this shared server. To run mdictearly on your own trial ",
        "data, install the package and run it locally, so no patient data leaves ",
        "your institution."),''')
s = s.replace('''  observe({ if (input$src=="example") { raw$ae <- ae_example$ae; raw$pt <- ae_example$pt } })
  observeEvent(input$ae_file, raw$ae <- utils::read.csv(input$ae_file$datapath, stringsAsFactors=FALSE))
  observeEvent(input$pt_file, raw$pt <- utils::read.csv(input$pt_file$datapath, stringsAsFactors=FALSE))''',
'''  observe({ raw$ae <- ae_example$ae; raw$pt <- ae_example$pt })''')

# 4. the login gate
s = s.replace("shinyApp(ui, server)", """# --- password gate -----------------------------------------------------------
ui <- secure_app(ui, enable_admin = FALSE,
  tags_top = tags$div(style="text-align:center;margin-bottom:10px;",
    tags$h3(style="color:#1f3864;margin-bottom:2px;", "mdictearly"),
    tags$p(style="color:#555;font-size:13px;",
           "MDICT26 'Beyond CTCAE' working group - toxicity reporting prototype")),
  tags_bottom = tags$div(style="text-align:center;color:#777;font-size:12px;",
    "Access is limited to working-group members. Contact the study team for a login."))

secured_server <- function(input, output, session) {
  secure_server(check_credentials = check_credentials(CRED_DB, passphrase = DB_KEY))
  server(input, output, session)
}
shinyApp(ui, secured_server)""")

io.open(out + "/app.R", "w", encoding="utf-8").write(s)
print("app.R written: %d bytes" % len(s))
PY

echo "--- verifying ---"
grep -c "mdictearly::" "$OUT/app.R" || true | sed 's/^/  stray mdictearly:: refs: /'
grep -c "fileInput" "$OUT/app.R" || true | sed 's/^/  fileInput (upload) refs: /'
grep -c "secure_app\|secure_server" "$OUT/app.R" || true | sed 's/^/  shinymanager hooks: /'

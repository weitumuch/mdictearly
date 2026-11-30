# ---------------------------------------------------------------------------
# Create the login accounts for the hosted mdictearly prototype.
#
# EDIT the `people` table below, then run:   Rscript deploy/make_credentials.R
#
# Writes, into deploy/mdictearly-survey/:
#   credentials.sqlite  - encrypted account database (deployed with the app)
#   dbkey.R             - the passphrase that decrypts it (deployed, NOT shared)
# and prints each person's password ONCE. Passwords are not recoverable
# afterwards, so copy them out of the console now.
# ---------------------------------------------------------------------------
suppressMessages(library(shinymanager))
OUT <- file.path("deploy", "mdictearly-survey")
stopifnot(dir.exists(OUT))

# --- who gets access ------------------------------------------------------
# One row per person. `user` is what they type; `comment` is just a reminder
# for you. Add or remove rows freely, then re-run this script and redeploy.
people <- data.frame(
  user    = c("hilton",      "cassier",      "tu",          "esmo"),
  comment = c("J. Hilton",   "P. Cassier",   "W. Tu",       "ESMO office"),
  stringsAsFactors = FALSE
)

# --- generate ------------------------------------------------------------
set.seed(NULL)
mkpw <- function(n) vapply(seq_len(n), function(i) paste0(
  sample(c(LETTERS, letters, 2:9), 12, replace = TRUE), collapse = ""), character(1))

people$password <- mkpw(nrow(people))
people$admin    <- FALSE
people$start    <- as.character(Sys.Date())
people$expire   <- as.character(Sys.Date() + 365)   # access lapses after a year

key <- paste0(sample(c(LETTERS, letters, 0:9), 40, replace = TRUE), collapse = "")

create_db(credentials_data = people[, c("user","password","admin","start","expire","comment")],
          sqlite_path      = file.path(OUT, "credentials.sqlite"),
          passphrase       = key)

writeLines(c(
  "# Passphrase for credentials.sqlite. Deployed with the app; keep it out of",
  "# any public repository. Regenerate by re-running deploy/make_credentials.R.",
  sprintf('CRED_DB <- "credentials.sqlite"'),
  sprintf('DB_KEY  <- "%s"', key)), file.path(OUT, "dbkey.R"))

cat("\n", strrep("-", 62), "\n", sep = "")
cat("ACCOUNTS CREATED - copy these now, they are not recoverable\n")
cat(strrep("-", 62), "\n", sep = "")
for (i in seq_len(nrow(people)))
  cat(sprintf("  %-10s %-16s  (%s)\n", people$user[i], people$password[i], people$comment[i]))
cat(strrep("-", 62), "\n", sep = "")
cat("Access expires ", people$expire[1], ".\n", sep = "")
cat("Send each person their own line. Do not post the list in a group thread.\n\n")

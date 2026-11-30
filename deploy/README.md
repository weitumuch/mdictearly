# Hosting the mdictearly prototype for the MDICT26 survey

## Which host

| option | cost | who can see it | login needed by respondent |
|---|---|---|---|
| **GitHub Pages** (`deploy/mdictearly-wasm`, shinylive) | free, no limits | **anyone with the URL** | none |
| **shinyapps.io free + login gate** (`deploy/mdictearly-survey`) | free, 25 hrs/month | only accounts you create | username + password you issue |
| **Hugging Face private Space** | free | named collaborators only | a Hugging Face account each |

GitHub Pages cannot restrict access to a Shiny app. Pages on a private repo
needs GitHub Enterprise, and a shinylive app ships its code and data to the
browser anyway, so a password inside it could be read straight out of the
source. Use Pages when public is acceptable - which it is here, because the
bundled trial is synthetic - and the login build when it is not.

Posit is consolidating shinyapps.io into Connect Cloud; free accounts migrate
automatically on 28 January 2027. Connect Cloud's free tier is public-only
(private content consumes billable seats), so the login gate still earns its
keep there. Both builds come from the same source, so switching host is a
rebuild, not a rewrite.


## What gets deployed

`deploy/mdictearly-survey/` is a self-contained Shiny app. It contains **only**:

| path                 | what it is                                               |
|----------------------|----------------------------------------------------------|
| `app.R`              | the domain-organised app, upload disabled, login-gated    |
| `R/`                 | a copy of the mdictearly source (so no package install needed) |
| `data/ae_example.rda`| the **synthetic** example trial (122 patients)            |
| `credentials.sqlite` | encrypted account database                                |
| `dbkey.R`            | the passphrase that opens it                              |

`build_bundle.sh` copies only those paths, so the bundle cannot pick up real
trial data. The real CCTG files in `data/I236/` are excluded by `.Rbuildignore`
**and** `.gitignore`, and are never referenced by the app.

## Deploy (free shinyapps.io account)

1. Make the accounts - edit the `people` table first:

       Rscript deploy/make_credentials.R

   Copy the printed passwords. They are not recoverable.

2. Rebuild the bundle whenever `inst/shiny/app.R` or the package changes:

       bash deploy/build_bundle.sh
       Rscript deploy/make_credentials.R     # re-run: build wipes the folder

3. Connect your account once (token from shinyapps.io -> Account -> Tokens):

       Rscript -e 'rsconnect::setAccountInfo(name="NAME", token="TOKEN", secret="SECRET")'

4. Publish:

       Rscript -e 'rsconnect::deployApp("deploy/mdictearly-survey", appName="mdictearly-mdict")'

Free tier gives 5 apps and 25 active hours/month. For a survey window that is
usually enough; watch the hours in the shinyapps.io dashboard and upgrade for
the few weeks the survey is open if it runs short.

## Access

Anyone with the URL reaches the login page; only the accounts you created get
in. Send each person their own credentials privately, not in a group thread.
Access expires one year from creation (set in `make_credentials.R`).

To add or remove someone: edit `people`, re-run `make_credentials.R`, redeploy.
This reissues everyone's password, so for a single addition it is easier to add
the row and tell only the new person.

## Why upload is disabled on the hosted build

76% of round-1 respondents said local execution matters. A public server is the
wrong place for patient-level trial data, so the hosted build runs the synthetic
trial only. Anyone who wants to point mdictearly at their own data installs the
package and runs it locally.

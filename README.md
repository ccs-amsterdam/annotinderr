# annotinderr

An R client for the researcher API of an [AnnoTinder](https://github.com/ccs-amsterdam/annotinder) server: create studies, upload units, deploy designs and download the answers.

> This is a rewrite for the new AnnoTinder API (see #5) and is in early development. Creating and deploying studies and downloading the answers work; agreement and other analysis helpers are still to come.

## Installation

```r
# install.packages("remotes")
remotes::install_github("ccs-amsterdam/annotinderr")
```

This package was called `annotinder` while in development (in `ccs-amsterdam/annotinder-r`). That name stays with the older package, for standalone annotation from R; this one is `annotinderr`.

## Logging in

```r
library(annotinderr)
annotinder_login("https://annotinder.example.org")
list_studies()
```

The first time, this opens your browser: log in to AnnoTinder and allow the R package (you choose its scopes, which studies it may use, and for how long, 30 or 90 days). The key it gets is saved in your R configuration folder, readable only by you, so later logins don't need the browser until it expires. It shows in your key list in AnnoTinder, where you can revoke it; `annotinder_logout()` forgets the saved key.

For scripts and CI, make a key by hand in AnnoTinder (your account page) and set `ANNOTINDER_SERVER` and `ANNOTINDER_KEY`, e.g. in `.Renviron`, or give it as `annotinder_login(server, key = "atk_...")`.

Errors from the server become R conditions with classes `annotinder_error_<code>`, `annotinder_http_<status>` and `annotinder_error`, so you can handle them with `tryCatch()`.

## Usage

A study has units (the things to code), a design (what coders see and answer) and coders. Build the design in R with `design()`, `unit_loop()` and `question()`: nothing is sent to the server until you create the study.

```r
units <- data.frame(
  id = c("h1", "h2", "h3"),
  headline = c("Economy grows faster than expected",
               "Factory closes, 300 jobs lost",
               "City council meets on Tuesday")
)

d <- design(
  unit_loop(
    question("sentiment", "Is this good or bad news?",
             options = c(negative = "Bad news", neutral = "Neither", positive = "Good news")),
    layout = "## $unit.headline"
  ),
  title = "News headlines"
)
d  # prints an overview of the design
```

`create_study()` creates the study with its units, design and coders in one go, as a draft. It then checks deploying it: what would happen, and any errors or warnings (e.g. units no coder gets). If all is well, deploy it, and get a link for each coder:

```r
study <- create_study("headlines", units, d, coders = c("anna", "bob"))
deploy(study$id)
list_links(study$id)
```

`deploy()` checks again, and deploys only if there are no warnings; with `mode = "force"` it deploys despite them. To create and deploy in one go, use `create_study(..., deploy = "yes")` (or `"force"`).

Leave out `coders` to have a crowd code, with one link for anyone.

You can also build a study step by step, e.g. to change its design later. Each `upload_design()` saves a new design version, as a draft until you deploy it:

```r
study <- create_study("headlines")
upload_units(study$id, units)
upload_design(study$id, d, note = "first version")
deploy(study$id)  # checks and deploys the latest design version
list_links(study$id)
```

## Downloading the answers

`download_annotations()` downloads all answers as one long table: a row per value (or per scale item, span or relation); `download_unit_versions()` gives the units as the coders saw them, to join on `unitVersionId`. `download_annotations_raw()` gives the answers as the server stores them, a row per answer:

```r
a <- download_annotations(study$id)

units <- download_unit_versions(study$id)[c("id", "headline")]
a <- merge(a, units, by.x = "unitVersionId", by.y = "id", all.x = TRUE)
```

To get only what is new since an earlier download, use `download_annotations(study$id, after = max(a$id))`. Answers a coder changed keep their row, so download everything again to be sure you have the final answers.

## Development

The unit tests run without a server. The integration tests run against a development server:

```sh
# in the annotinder repository
pnpm dev
pnpm --filter @annotinder/server keys create --email a@uni.nl --label "R tests" --role researcher
```

```sh
ANNOTINDER_TEST_SERVER=http://localhost:8787 ANNOTINDER_TEST_KEY=atk_... \
  Rscript -e 'devtools::test()'
```


In CI (`.github/workflows/R-CMD-check.yaml`) the integration tests run against the published server image (`ghcr.io/ccs-amsterdam/annotinder`, the latest release and `main`) with Postgres, on every push and weekly.

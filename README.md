# annotinder

An R client for the researcher API of an [AnnoTinder](https://github.com/ccs-amsterdam/annotinder) server: create studies, upload units, deploy designs and download the answers.

> This is a rewrite for the new AnnoTinder API (see #5) and is in early development. Creating and deploying studies works; downloading the answers does not yet.

## Installation

```r
# install.packages("remotes")
remotes::install_github("ccs-amsterdam/annotinder-r@api-client")
```

The new client is on the `api-client` branch for now; `main` still has the client for the old backend.

## Logging in

Make a personal API key (`atk_...`) in the AnnoTinder web interface, then:

```r
library(annotinder)
annotinder_login("https://annotinder.example.org")  # asks for the key
list_studies()
```

`annotinder_login()` sets the environment variables `ANNOTINDER_SERVER` and `ANNOTINDER_KEY`. For scripts, you can also set them in `.Renviron`.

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

Errors from the server become R conditions with classes `annotinder_error_<code>`, `annotinder_http_<status>` and `annotinder_error`, so you can handle them with `tryCatch()`.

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

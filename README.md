# annotinder

An R client for the researcher API of an [AnnoTinder](https://github.com/ccs-amsterdam/annotinder) server: create studies, upload units, deploy designs and download the answers.

> This is a rewrite for the new AnnoTinder API (see #5) and is in early development. Only the basics (login, studies) work so far.

## Installation

```r
# install.packages("remotes")
remotes::install_github("ccs-amsterdam/annotinder-r")
```

## Logging in

Make a personal API key (`atk_...`) in the AnnoTinder web interface, then:

```r
library(annotinder)
annotinder_login("https://annotinder.example.org")  # asks for the key
list_studies()
```

`annotinder_login()` sets the environment variables `ANNOTINDER_SERVER` and `ANNOTINDER_KEY`. For scripts, you can also set them in `.Renviron`.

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

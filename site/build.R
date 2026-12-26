# Build the documentation website into docs/ (the folder Netlify publishes).
#
# publico turns Markdown into HTML but does not run R, so this script:
#   1. knits site/index.Rmd and vignettes/*.Rmd to Markdown, keeping the
#      htmlwidgets live, in a temporary copy of the package skeleton;
#   2. runs publico on it. DESCRIPTION and man/ are linked next to the
#      Markdown so publico generates the reference section.
#
# Run from the package root, with g2r installed: Rscript site/build.R

# A custom error handler (e.g. in .Rprofile) can keep a script running after an
# error; always halt, so that a failed build never touches docs/.
options(error = NULL)

stopifnot(file.exists("DESCRIPTION"), dir.exists("site"))
if (!nzchar(Sys.which("publico"))) {
  stop("publico not found: go install github.com/devOpifex/publico@latest")
}

# Sidebar order; a vignette missing from this list is an error.
articles <- c(
  "get-started", "installation", "quick", "figures", "graph", "map",
  "recipes", "advanced", "aspects", "tooltip", "adjust", "axis", "gauges",
  "info", "planes", "motif", "animations", "interplay-state", "crosstalk",
  "shiny", "actions", "gallery", "examples", "contribute"
)
vignettes <- tools::file_path_sans_ext(list.files("vignettes", "\\.Rmd$"))
unlisted <- setdiff(vignettes, c("docs", articles))
if (length(unlisted)) {
  stop("add to `articles` in site/build.R: ", toString(unlisted))
}

root <- normalizePath(".")
stage <- tempfile("g2r-site-")
src <- file.path(stage, "site")
dir.create(file.path(src, "0-articles"), recursive = TRUE)
dir.create(file.path(src, "1-news"))
# publico requires an index.md in every folder, so the JavaScript libraries and
# figures are kept out of its input and copied to docs/ afterwards. Each page
# writes to its own folder, as pages are knitted in parallel.
extra <- function(i) file.path(stage, "extra", i)
file.symlink(file.path(root, c("DESCRIPTION", "man")), stage)

# Knit one file. Runs in its own R process so vignettes cannot affect each other.
knit_page <- function(input, output, title, extra) {
  options(knitr.table.format = "html")
  up <- if (basename(dirname(output)) == "site") "" else "../"
  libs <- file.path(extra, "libs")
  here <- if (up == "") extra else file.path(extra, "articles")
  dir.create(libs, recursive = TRUE)
  dir.create(here, showWarnings = FALSE)
  setwd(here)
  name <- tools::file_path_sans_ext(basename(input))

  # the options rmarkdown sets for HTML output: print widgets as HTML
  knitr::opts_knit$set(rmarkdown.pandoc.to = "html", out.format = "markdown")
  knitr::render_markdown()
  knitr::opts_chunk$set(
    fig.path = paste0("figures/", name, "-"), dpi = 96, fig.retina = 2,
    screenshot.force = FALSE, error = FALSE
  )
  set.seed(1)
  knitr::knit(input, output, quiet = TRUE, envir = new.env(parent = globalenv()))

  # Bootstrap would restyle the page; style.css has the few classes needed
  deps <- htmltools::resolveDependencies(
    Filter(function(x) inherits(x, "html_dependency"), knitr::knit_meta())
  )
  deps <- Filter(function(x) !startsWith(x$name, "bootstrap"), deps)
  deps <- lapply(deps, htmltools::copyDependencyToDir, libs)
  deps <- lapply(deps, htmltools::makeDependencyRelative, dirname(libs))
  head <- htmltools::renderDependencies(
    deps, "file", hrefFilter = function(x) paste0(up, x)
  )

  md <- readLines(output, encoding = "UTF-8")
  yaml <- which(md == "---")[1:2]
  md <- md[-seq_len(yaml[2])]
  md <- gsub("<!--/?html_preserve-->", "", md)
  # a blank line lets publico parse the Markdown inside the panels
  md <- sub('^<div class="panel-body">$', '<div class="panel-body">\n', md)
  writeLines(c(paste("#", title), "", strsplit(head, "\n")[[1]], "", md), output, useBytes = TRUE)
}

pages <- data.frame(
  input = file.path(root, c("site/index.Rmd", "vignettes/docs.Rmd", sprintf("vignettes/%s.Rmd", articles))),
  output = file.path(src, c(
    "index.md", "0-articles/index.md",
    sprintf("0-articles/%02d-%s.md", seq_along(articles), articles)
  ))
)
pages$title <- vapply(pages$input, function(f) rmarkdown::yaml_front_matter(f)$title, "")
pages$title[2] <- "Docs"

run <- function(i) {
  log <- file.path(stage, paste0(i, ".log"))
  tryCatch({
    callr::r(
      knit_page, as.list(pages[i, c("input", "output", "title")]) |> c(extra = extra(i)),
      stdout = log, stderr = "2>&1"
    )
    NULL
  }, error = function(e) {
    paste0(basename(pages$input[i]), ":\n", paste(tail(readLines(log), 15), collapse = "\n"))
  })
}
failed <- unlist(parallel::mclapply(
  seq_len(nrow(pages)), run,
  mc.cores = min(4L, parallel::detectCores()), mc.preschedule = FALSE
))
if (length(failed)) {
  stop("could not knit:\n", paste(failed, collapse = "\n\n"), call. = FALSE)
}

# Static files and pages
assets <- setdiff(list.files("site"), c("build.R", "index.Rmd", "articles"))
ok <- c(
  file.copy(file.path("site", assets), src),
  file.copy(list.files("site/articles", full.names = TRUE), file.path(src, "0-articles")),
  file.copy("LICENSE.md", src)
)
stopifnot(ok)
writeLines(c("# News", "", sub("^#", "##", readLines("NEWS.md"))), file.path(src, "1-news/index.md"))

out <- file.path(stage, "out")
status <- system2("publico", c(
  "-in", shQuote(src), "-out", shQuote(out),
  "-highlight", "github", "-repo", "https://github.com/devOpifex/g2r"
))
if (status != 0) stop("publico failed")
for (i in seq_len(nrow(pages))) {
  stopifnot(file.copy(list.files(extra(i), full.names = TRUE), out, recursive = TRUE))
}

# Everything built: replace the content of docs/.
unlink(list.files("docs", full.names = TRUE), recursive = TRUE)
stopifnot(file.copy(list.files(out, full.names = TRUE), "docs", recursive = TRUE))
unlink(stage, recursive = TRUE)
message("Site built in docs/")

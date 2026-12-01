# Builds the side-by-side walk-throughs. From the repository root:
#
#   Rscript guides/build.R
#
# Each page in guides/pages/ is run against the current source of mStats. Every
# value taken from the source page is compared with what mStats computes, and
# the result is written to guides/html/<page>.html. Exits with an error if a
# value differs.

.libPaths(c(Sys.getenv("R_LIBS_USER"), .libPaths()))
if (!file.exists("DESCRIPTION")) stop("run from the repository root")
if (getRversion() < "4.5") stop("the guides need R 4.5 or later")

library_dir <- file.path(tempdir(), "guide-library")
dir.create(library_dir, showWarnings = FALSE)
staged <- file.path(tempdir(), "guide-source", "mStats")
dir.create(staged, recursive = TRUE)
invisible(file.copy(c("DESCRIPTION", "NAMESPACE", "LICENSE", "R", "man"),
                    staged, recursive = TRUE))
utils::install.packages(staged, repos = NULL, type = "source",
                        lib = library_dir, quiet = TRUE)
library(mStats, lib.loc = library_dir)
source("benchmarks/harness.R")  # for half_unit()

# the data file, downloaded if needed and checked against its recorded hash
data_file <- function(name) {
  id <- paste0("stata/", name, ".dta")
  sources <- utils::read.csv("benchmarks/sources.csv")
  source <- sources[sources$id == id, ]
  if (nrow(source) != 1L) stop("no recorded source for ", id)
  file <- file.path("benchmarks", "cache", "data", id)
  if (!file.exists(file)) {
    dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
    utils::download.file(source$url, file, mode = "wb", quiet = TRUE)
  }
  if (unname(tools::sha256sum(file)) != source$sha256) {
    stop(id, " differs from the recorded file")
  }
  normalizePath(file, winslash = "/")
}

escape <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  gsub(">", "&gt;", x, fixed = TRUE)
}

tag <- function(name, ..., class = NULL) {
  # join the pieces end to end; pasting them side by side would recycle them
  content <- paste(unlist(list(...)), collapse = "")
  paste0("<", name,
         if (!is.null(class)) paste0(' class="', class, '"'), ">",
         content, "</", name, ">")
}

# runs code as typed at the console, returning what it prints
run_code <- function(code, env) {
  utils::capture.output(
    for (expression in parse(text = code)) {
      result <- withVisible(eval(expression, env))
      if (result$visible) print(result$value)
    })
}

compare <- function(entry, env) {
  got <- as.numeric(unlist(eval(entry$mstats, env)))
  same <- length(got) == length(entry$page) &&
    all(abs(got - as.numeric(entry$page)) <=
          vapply(entry$page, half_unit, 0) * (1 + 1e-6))
  # show mStats' value to as many decimals as the page prints
  places <- nchar(sub("^[^.]*[.]?", "", entry$page))
  shown <- if (length(got) == length(places)) {
    sprintf("%.*f", places, got)
  } else format(got, digits = 7)
  list(item = entry$item, page = paste(entry$page, collapse = ", "),
       mstats = paste(shown, collapse = ", "), same = isTRUE(same),
       count = length(entry$page))
}

build_page <- function(file) {
  spec <- new.env()
  sys.source(file, spec)
  page <- spec$page
  env <- new.env(parent = globalenv())
  old <- setwd(dirname(data_file(page$data)))
  on.exit(setwd(old))
  options(width = 76)
  done <- lapply(spec$steps, function(step) {
    # the loading step names the file as a reader would, from its folder
    output <- run_code(step$r, env)
    checks <- lapply(step$values, compare, env = env)
    status <- if (any(!vapply(checks, `[[`, TRUE, "same"))) {
      "differs"
    } else if (!is.null(step$gap)) "gap" else "match"
    c(step, list(output = output, checks = checks, status = status))
  })
  setwd(old)
  done_values <- unlist(lapply(done, function(s) {
    lapply(s$checks, function(check) rep(check$same, check$count))
  }))
  label <- c(match = "Values match", gap = "Not built in",
             differs = "Values differ")
  badge <- function(status) tag("span", label[[status]], class = status)
  contents <- vapply(done, function(s) {
    tag("tr", tag("td", '<a href="#', s$id, '">', escape(s$title), "</a>"),
        tag("td", tag("code", gsub("\n", "<br>", escape(s$stata)))),
        tag("td", badge(s$status)))
  }, "")
  body <- vapply(done, function(s) {
    checks <- if (length(s$checks)) {
      tag("table",
          tag("tr", tag("th", "Compared"), tag("th", "Stata (on the page)"),
              tag("th", "mStats"), tag("th", "Same?")),
          vapply(s$checks, function(check) {
            tag("tr", tag("td", escape(check$item)), tag("td", check$page),
                tag("td", check$mstats),
                tag("td", if (check$same) "yes" else "NO",
                    class = if (check$same) "match" else "differs"))
          }, ""), class = "values")
    } else tag("p", "No values compared for this step.", class = "note")
    paste0(
      '<section id="', s$id, '">',
      tag("h2", escape(s$title), " ", badge(s$status)),
      tag("p", escape(s$explain)),
      if (!is.null(s$gap)) tag("p", escape(s$gap), class = "gapnote"),
      '<div class="pair">',
      tag("div", tag("h3", "Stata"), tag("pre", escape(s$stata))),
      tag("div", tag("h3", "mStats"), tag("pre", escape(s$r))),
      "</div>",
      if (length(s$output)) {
        paste0(tag("h3", "mStats output"),
               tag("pre", escape(paste(s$output, collapse = "\n")),
                   class = "output"))
      },
      checks,
      if (length(s$notes)) {
        tag("ul", vapply(s$notes, function(n) tag("li", escape(n)), ""),
            class = "note")
      },
      "</section>")
  }, "")
  link <- paste0('<a href="', page$source_url, '">', escape(page$source_name),
                 "</a>")
  html <- c(
    "<!doctype html>", '<html lang="en">', "<head>", '<meta charset="utf-8">',
    '<meta name="viewport" content="width=device-width, initial-scale=1">',
    tag("title", escape(page$title)),
    tag("style", paste(readLines(file.path(root, "guides/style.css")),
                       collapse = "\n")),
    "</head>", "<body>", tag("h1", escape(page$title)),
    tag("p", "Follows ", link, ". Open that page alongside to see Stata's ",
        "full output; only the values compared are repeated here."),
    tag("p", escape(page$data_note), class = "note"),
    tag("p", tag("strong", sum(done_values), " of ", length(done_values),
                 " values match"), ". Built ", format(Sys.Date()), " with ",
        escape(R.version.string), ". Stata was not run."),
    tag("table", tag("tr", tag("th", "Step"), tag("th", "Stata command"),
                     tag("th", "Result")), contents, class = "contents"),
    body, "</body>", "</html>")
  target <- file.path(root, "guides", "html",
                      sub("[.]R$", ".html", basename(file)))
  dir.create(dirname(target), showWarnings = FALSE)
  writeLines(enc2utf8(html), target, useBytes = TRUE)
  cat(basename(target), ": ", sum(done_values), " of ", length(done_values),
      " values match; ", sum(vapply(done, function(s) s$status == "gap", TRUE)),
      " steps not built in\n", sep = "")
  all(done_values)
}

root <- normalizePath(getwd(), winslash = "/")
pages <- normalizePath(list.files("guides/pages", "[.]R$", full.names = TRUE),
                       winslash = "/")
passed <- vapply(pages, function(file) {
  setwd(root)
  build_page(file)
}, TRUE)
if (!all(passed)) quit(status = 1L)

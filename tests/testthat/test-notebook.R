# flowr_notebook(): the cell-order query, made readable.

# A cell-order answer as flowR 2.17.22 gives it, for a three-cell notebook whose
# first cell reads what the second binds.
.nb_answer <- function() {
  need <- function(name, providers) list(name = name, resource = "variable", id = 1L,
                                         anyOf = list(), providers = as.list(providers))
  bind <- function(name, resource = "variable") list(binds = list(resource = resource, name = name, kind = "value"))
  list(
    cells = list(
      list(cell = list(head = 1L, from = 2L, to = 2L, tail = 3L, runner = "knitr"),
           effects = list(bind("y")), needs = list(need("x", 1L))),
      list(cell = list(head = 4L, from = 5L, to = 6L, tail = 7L, runner = "knitr"),
           effects = list(bind("x"), bind("dplyr", "package"),
                          bind("search-path:dplyr", "state")), needs = list()),
      list(cell = list(head = 8L, from = 9L, to = 9L, tail = 10L, runner = "knitr", inline = TRUE),
           effects = list(), needs = list(need("y", 0L)))),
    order = list(0L, 1L, 2L),
    failures = list(list(cell = 0L, at = 0L, missing = list(need("x", 1L)))),
    hazards = list(),
    orders = list(list(1L, 0L, 2L)), firstOrder = list(1L, 0L, 2L),
    count = 1L, countExact = "1", possible = 6L, more = FALSE, lacking = list(),
    states = list(list(cell = 0L, state = "stale"), list(cell = 1L, state = "edited")),
    nextSteps = list(list(cell = 0L, mark = "blocked"), list(cell = 1L, mark = "safe"),
                     list(cell = 2L, mark = "strands")),
    texts = list(
      failures = list("cell 1 uses x from cell 2, which comes after it"),
      hazards = list(), links = list(),
      states = list(list(cell = 0L, label = "stale", reason = "cell 2 changed", issue = FALSE)),
      nextSteps = list(list(cell = 0L, mark = "blocked", note = "needs x, which cell 2 provides"),
                       list(cell = 1L, mark = "safe", note = ""),
                       list(cell = 2L, mark = "strands", note = "strands the notebook")))
  )
}

.nb_file <- function() {
  f <- withr::local_tempfile(fileext = ".Rmd", .local_envir = parent.frame())
  writeLines(c("```{r load}", "y <- x + 1", "```",
               "```{r, label = 'setup', echo = FALSE}", "x <- 5", "library(dplyr)", "```",
               "Inline: `r y`", "", ""), f)
  f
}

test_that("cell numbers go to flowR 0-based and stay arrays", {
  expect_null(flowr:::.flowr_cells0(NULL, "ran"))
  v <- flowr:::.flowr_cells0(c(2, 1), "ran")
  expect_identical(unclass(v), c(1L, 0L))
  expect_s3_class(v, "AsIs")
  expect_match(as.character(jsonlite::toJSON(list(a = flowr:::.flowr_cells0(3, "x")), auto_unbox = TRUE)),
               "[2]", fixed = TRUE)
  expect_error(flowr:::.flowr_cells0(0, "edited"), "counting from 1")
  expect_error(flowr:::.flowr_cells0("a", "edited"), "counting from 1")
})

test_that("chunk labels are read from every notebook format", {
  lab <- flowr:::.flowr_chunk_label
  expect_identical(lab("```{r load}"), "load")
  expect_identical(lab("```{r load, echo = FALSE}"), "load")
  expect_identical(lab("```{r, label = 'setup', echo = FALSE}"), "setup")
  expect_identical(lab("```{r echo = FALSE}"), "")
  expect_identical(lab("```{r}"), "")
  expect_identical(lab("<<plot, fig = TRUE>>="), "plot")
  expect_identical(lab("<<>>="), "")
  expect_identical(lab("# %% load the data"), "load the data")
  expect_identical(lab("# %% [markdown]"), "")
  expect_identical(lab("x <- 1"), "")
})

test_that("Jupyter run history comes from the execution counts", {
  f <- withr::local_tempfile(fileext = ".ipynb")
  writeLines(jsonlite::toJSON(list(cells = list(
    list(cell_type = "code", source = list("y <- x"), execution_count = 3L),
    list(cell_type = "markdown", source = list("# hi")),
    list(cell_type = "code", source = list("x <- 1"), execution_count = 1L),
    list(cell_type = "code", source = list("z <- 2"), execution_count = NULL)
  )), auto_unbox = TRUE, null = "null"), f)
  expect_identical(flowr:::.flowr_ipynb_runs(f), c(2L, 1L))
  writeLines("not json", f)
  expect_identical(flowr:::.flowr_ipynb_runs(f), integer(0))
})

test_that("the answer becomes a 1-based, labelled cell table", {
  f <- .nb_file()
  nb <- flowr:::.flowr_notebook_object(.nb_answer(), file = f, folder = NULL,
                                       ran = c(2L, 1L), recorded = FALSE, files_mode = FALSE)
  expect_s3_class(nb, "flowr_notebook")
  df <- as.data.frame(nb)
  expect_identical(df$cell, 1:3)
  expect_identical(df$label, c("load", "setup", "inline"))
  expect_identical(df$lines, c("2", "5-6", "9"))
  expect_identical(df$reads, c("x", "", "y"))
  # attaching a package also changes the search path; only the package shows
  expect_identical(df$binds, c("y", "x, pkg:dplyr", ""))
  expect_identical(df$state, c("stale", "edited", NA))
  expect_identical(df$next_step, c("blocked", "safe", "strands"))
  expect_false(nb$runs_top_down)
  expect_identical(nb$failing, 1L)
  expect_identical(nb$first_order, c(2L, 1L, 3L))
  expect_identical(nb$orders, list(c(2L, 1L, 3L)))
})

test_that("a notebook prints its verdict, cells, session and next steps", {
  f <- .nb_file()
  nb <- flowr:::.flowr_notebook_object(.nb_answer(), file = f, folder = NULL,
                                       ran = c(2L, 1L), recorded = TRUE, files_mode = FALSE)
  withr::local_options(flowr.ascii = TRUE)
  out <- paste(capture.output(print(nb, color = FALSE)), collapse = "\n")
  expect_match(out, "notebook file.*\\.Rmd \\| 3 cells  \\(knitr\\)")
  expect_match(out, "x does not run top to bottom: 1 cell fails", fixed = TRUE)
  expect_match(out, "> runs in the order 2 -> 1 -> 3", fixed = TRUE)
  expect_match(out, "1 order runs every cell (of 6 possible)", fixed = TRUE)
  expect_match(out, "cell 1 uses x from cell 2, which comes after it", fixed = TRUE)
  expect_match(out, "session (from the recorded runs)", fixed = TRUE)
  expect_match(out, "cell 1 (load) is stale: cell 2 changed", fixed = TRUE)
  expect_match(out, "safe to run next: 2", fixed = TRUE)
  expect_match(out, "cell 1 (load) needs x, which cell 2 provides", fixed = TRUE)
  expect_false(grepl("\033[", out, fixed = TRUE))
})

test_that("a notebook that runs says so, and counts its orders", {
  ans <- .nb_answer()
  ans$failures <- list(); ans$texts <- NULL; ans$states <- NULL; ans$nextSteps <- NULL
  ans$countExact <- NULL; ans$count <- 40L; ans$countCut <- "time"; ans$estimate <- 1234.5
  nb <- flowr:::.flowr_notebook_object(ans, file = .nb_file(), folder = NULL,
                                       ran = NULL, recorded = FALSE, files_mode = FALSE)
  withr::local_options(flowr.ascii = TRUE)
  out <- paste(capture.output(print(nb, color = FALSE)), collapse = "\n")
  expect_match(out, "v runs top to bottom", fixed = TRUE)
  expect_match(out, "~1,230 orders run every cell", fixed = TRUE)
  expect_false(grepl("next steps", out, fixed = TRUE))
})

test_that("flowr_notebook() validates its input before connecting", {
  expect_error(flowr_notebook(), "either a notebook `file` or a project `folder`")
  expect_error(flowr_notebook(file = "a.Rmd", folder = "."), "either")
  expect_error(flowr_notebook(file = tempfile(fileext = ".Rmd")), "not found")
})

test_that("notebook lint findings read as sentences", {
  msg <- flowr:::.flowr_lint_message
  expect_identical(
    msg("notebook-cell-order", list(name = "x", resource = "variable", cell = 0L,
                                    providers = list(1L, 2L), providedAt = list(11L, 16L),
                                    providerFails = FALSE)),
    "cell 1 reads `x`, which only cell 2 (line 11) or cell 3 (line 16) further down provides, so the notebook does not run top to bottom")
  expect_identical(
    msg("notebook-cell-order", list(name = "y", resource = "variable", cell = 2L,
                                    providers = list(0L), providedAt = list(6L), providerFails = TRUE)),
    "cell 3 reads `y`, which only cell 1 (line 6) provides, but that cell fails when the notebook runs top to bottom")
  expect_match(msg("notebook-cell-order", list(name = "ggplot", resource = "package", cell = 0L,
                                               providers = list(1L))),
               "calls `ggplot`, whose package only cell 2 further down provides")
  expect_identical(
    msg("project-entry-point", list(files = list("/p/a.R", "/p/b.R"), runs = TRUE)),
    "the scripts a.R, b.R depend on each other, but no entry file runs them; add a main.R that sources them in this order")
  expect_match(msg("autoload-files", list(filePath = "/p/.Rprofile")), "`.Rprofile` runs automatically")
})

test_that("real engine orders the cells of R Markdown and Jupyter notebooks", {
  testthat::skip_on_cran()
  if (!flowr_is_installed("binary") && !flowr_is_installed("node") &&
      !flowr_is_installed("bundled")) {
    testthat::skip("no flowR engine available")
  }
  s <- flowr_connect()
  on.exit(flowr_disconnect(s), add = TRUE)
  f <- .nb_file()
  nb <- flowr_notebook(f, session = s)
  expect_false(nb$runs_top_down)
  expect_true(1L %in% nb$failing)
  expect_identical(nb$first_order[1:2], c(2L, 1L))
  expect_identical(nb$cells$label[1:2], c("load", "setup"))
  live <- flowr_notebook(f, ran = c(2, 1), edited = 2, changed = 2, session = s)
  expect_identical(live$cells$state[[2]], "edited")
  expect_true(1L %in% live$affected)

  j <- withr::local_tempfile(fileext = ".ipynb")
  writeLines(jsonlite::toJSON(list(
    cells = list(list(cell_type = "code", metadata = setNames(list(), character(0)),
                      source = list("y <- x + 1"), outputs = list(), execution_count = 2L),
                 list(cell_type = "code", metadata = setNames(list(), character(0)),
                      source = list("x <- 5"), outputs = list(), execution_count = 1L)),
    metadata = list(kernelspec = list(name = "ir", language = "R", display_name = "R")),
    nbformat = 4L, nbformat_minor = 5L), auto_unbox = TRUE), j)
  jn <- flowr_notebook(j, session = s)
  expect_true(jn$recorded)
  expect_identical(jn$ran, c(2L, 1L))
  expect_identical(jn$cells$state[[1]], "out of order")
  expect_output(print(jn), "from the recorded runs")
})

test_that("overlapping quick fixes are counted, identical ones applied once", {
  apply <- flowr:::.flowr_apply_fixes_to_text
  text <- "a\nb\nc"
  reorder <- list(sl = 1L, sc = 1L, el = 3L, ec = 1L, replacement = "c\nb\na")
  inner <- list(sl = 2L, sc = 1L, el = 2L, ec = 1L, replacement = "B")
  res <- apply(text, list(reorder, reorder))
  expect_identical(res$text, "c\nb\na")
  expect_identical(c(res$applied, res$skipped), c(1L, 0L))
  res <- apply(text, list(reorder, inner))
  expect_identical(res$text, "a\nB\nc")
  expect_identical(c(res$applied, res$skipped), c(1L, 1L))
  expect_message(flowr:::.flowr_note_skipped(1L), "1 quick fix overlapped another and was skipped")
  expect_silent(flowr:::.flowr_note_skipped(0L))
})

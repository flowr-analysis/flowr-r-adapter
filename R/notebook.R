# Notebooks -------------------------------------------------------------------
#
# A friendly wrapper over flowR's `cell-order` query (flowR >= 2.17.14): which
# cells of a notebook read what other cells provide, whether the notebook runs
# top to bottom, which orders do run it, and, given the order a live session
# ran the cells in (and which cells were edited since), which cells are stale
# and what running each cell next would do. flowR counts cells from 0; this
# wrapper speaks R's 1-based numbering in both directions.

# Notebook formats flowR reads as cells (besides `# %%` scripts, which are .R).
.flowr_notebook_ext <- c("Rmd", "rmd", "qmd", "Qmd", "ipynb", "Rnw", "rnw", "Snw", "snw")

#' Check in which order the cells of a notebook run
#'
#' Analyses an R Markdown, Quarto, Jupyter (R kernel), Sweave or `# %%`
#' notebook --- or the scripts of a project folder --- and reports what each
#' cell reads from and provides to the others: whether the notebook runs top
#' to bottom, which cells fail and why, order-dependent hazards (a cell that
#' builds on its own result, a name several cells bind), and the orders that
#' do run every cell.
#'
#' Pass the order a live session ran the cells in (`ran`) and the cells you
#' edited since (`edited`) to see which results are stale and what running
#' each cell next would do: `safe` keeps an order that runs the rest, `strands`
#' runs but leaves no such order (a dead end), `blocked` lacks something the
#' session does not hold yet, and `ran` is done. For a Jupyter notebook the
#' run history is read from the execution counts it recorded.
#'
#' @param file A notebook file: `.Rmd`, `.qmd`, `.ipynb`, `.Rnw`, or an `.R`
#'   script split into cells with `# %%` markers.
#' @param folder Instead of `file`, a project folder: its `.R` files are then
#'   the units, and the answer says in which order they run (and which file,
#'   such as a `main.R`, says so).
#' @param ran The cells in the order a session ran them, a cell as often as it
#'   ran (1-based). `NULL` reads the recorded execution counts of a Jupyter
#'   notebook and means "no session" otherwise; `FALSE` ignores recorded runs.
#' @param edited Cells whose code changed since they last ran (1-based).
#' @param changed Cells that ran again or changed, to ask which other cells
#'   this affects (1-based).
#' @param order An order of the cells to check instead of top to bottom.
#' @param orders How many working orders to list.
#' @param runner What runs the cells: `"knitr"`, `"session"` or `"jupyter"`.
#'   By default the runner of the format (knitr for R Markdown and Quarto,
#'   Jupyter for `.ipynb`, one R session for `# %%` scripts and Sweave).
#' @param session A `flowr_session`; the central default is used when `NULL`.
#' @return A `flowr_notebook`: `$cells`, a data frame with one row per cell
#'   (`cell`, `label`, `lines`, `reads`, `binds`, `state`, `next_step`,
#'   `note`); `$runs_top_down`; `$failures`, `$hazards`, `$links` (sentences);
#'   `$orders` (working orders, 1-based), `$first_order`, `$count` and
#'   `$possible`; `$affected` (for `changed`); and `$raw`, flowR's answer.
#'   `as.data.frame()` gives `$cells`.
#' @seealso [flowr_lint()] (rules `notebook-cell-order` and
#'   `project-entry-point`), [query()] with `type = "cell-order"` for the raw
#'   answer.
#' @export
#' @examples
#' \dontrun{
#' nb <- tempfile(fileext = ".Rmd")
#' writeLines(c("```{r load}", "y <- x + 1", "```",
#'              "```{r setup}", "x <- 5", "```"), nb)
#' flowr_notebook(nb)                          # fails top to bottom; run 2, then 1
#' flowr_notebook(nb, ran = c(2, 1), edited = 2)  # cell 1 is now stale
#' flowr_notebook("analysis.ipynb")            # run history from execution counts
#' flowr_notebook(folder = "scripts/")         # order of a project's scripts
#' }
flowr_notebook <- function(file = NULL, folder = NULL, ran = NULL, edited = NULL,
                           changed = NULL, order = NULL, orders = 3L, runner = NULL,
                           session = NULL) {
  done <- .flowr_timer("notebook"); on.exit(done(), add = TRUE)
  if (is.null(file) == is.null(folder)) {
    .flowr_stop("give either a notebook `file` or a project `folder`")
  }
  if (!is.null(file) && !file.exists(file)) {
    .flowr_stop("notebook file not found: ", file)
  }
  if (!is.null(runner)) {
    runner <- match.arg(runner, c("knitr", "session", "jupyter"))
  }
  files_mode <- !is.null(folder)
  recorded <- FALSE
  if (isFALSE(ran)) {
    ran <- NULL
  } else if (is.null(ran) && !files_mode && .flowr_is_ipynb(file)) {
    ran <- .flowr_ipynb_runs(file)
    recorded <- length(ran) > 0
    if (!recorded) ran <- NULL
  }
  session <- .flowr_resolve_session(session)
  an <- .flowr_input_analysis(NULL, file, folder, FALSE, session)$an
  q <- list(type = "cell-order", orders = as.integer(orders),
            order = .flowr_cells0(order, "order"), session = .flowr_cells0(ran, "ran"),
            edited = .flowr_cells0(edited, "edited"),
            changed = .flowr_cells0(changed, "changed"),
            runner = runner, files = if (files_mode) TRUE)
  if (!files_mode) {
    # names make flowR answer in words as well. Numbers read as flowR's own
    # default ("cell 3"); extra names are ignored, so a generous upper bound on
    # the cell count does without a second round trip to learn it.
    q$names <- I(as.character(seq_len(.flowr_cell_bound(file))))
  }
  q <- Filter(Negate(is.null), q)
  ask <- function(q) {
    res <- .flowr_request(session$con, list(type = "request-query",
      id = .flowr_session_id(session), filetoken = an$filetoken, query = I(list(q))))
    ans <- res$results[["cell-order"]]$results
    if (length(ans) == 0) .flowr_stop("flowR returned no cell-order answer")
    ans[[1]]
  }
  ans <- ask(q)
  # recorded runs name code cells by position; should flowR cut the notebook
  # differently, drop the history rather than mislabel every cell
  if (recorded && max(ran) > length(ans$cells)) {
    if (!isTRUE(flowr_option("quiet"))) {
      message("[flowr] the recorded runs do not match the cells; ignoring them")
    }
    q$session <- NULL
    ran <- NULL
    ans <- ask(q)
  }
  .flowr_notebook_object(ans, file = file, folder = folder, ran = ran,
                         recorded = recorded, files_mode = files_mode)
}

.flowr_is_ipynb <- function(file) {
  identical(tolower(tools::file_ext(file)), "ipynb")
}

# 1-based cell numbers to flowR's 0-based array (I() keeps a single number an
# array in the JSON).
.flowr_cells0 <- function(v, what) {
  if (is.null(v)) {
    return(NULL)
  }
  v <- suppressWarnings(as.integer(v))
  if (anyNA(v) || any(v < 1L)) {
    .flowr_stop("`", what, "` must hold cell numbers counting from 1")
  }
  I(v - 1L)
}

# An upper bound on how many cells a notebook can have.
.flowr_cell_bound <- function(file) {
  n <- tryCatch(length(readLines(file, warn = FALSE)), error = function(e) 0L)
  as.integer(min(max(4L * n + 16L, 256L), 20000L))
}

# The run history a Jupyter notebook recorded: its code cells ordered by their
# execution count (each count is the cell's last run). 1-based cell numbers.
.flowr_ipynb_runs <- function(file) {
  nb <- tryCatch(jsonlite::fromJSON(file, simplifyVector = FALSE), error = function(e) NULL)
  cells <- Filter(function(c) identical(c$cell_type, "code"), nb$cells %||% list())
  counts <- vapply(cells, function(c) {
    n <- c$execution_count
    if (is.numeric(n) && length(n) == 1L) as.integer(n) else NA_integer_
  }, integer(1))
  ran <- which(!is.na(counts))
  ran[order(counts[ran])]
}

# A label for each cell: the chunk label of R Markdown/Quarto/Sweave, the title
# of a `# %%` marker, "inline" for inline code; "" when there is none.
.flowr_cell_labels <- function(cells, file) {
  lines <- if (!is.null(file) && !.flowr_is_ipynb(file)) {
    tryCatch(readLines(file, warn = FALSE), error = function(e) character(0))
  } else {
    character(0)
  }
  at <- function(i) if (length(i) == 1L && !is.na(i) && i >= 1L && i <= length(lines)) lines[[i]] else ""
  vapply(cells, function(cf) {
    c <- cf$cell
    if (isTRUE(c$inline)) {
      return("inline")
    }
    head <- at(as.integer(c$head %||% NA))
    lab <- .flowr_chunk_label(head)
    if (!nzchar(lab) && length(lines)) {
      # Quarto's `#| label: x` in the first lines of the body
      body <- vapply(seq(as.integer(c$from %||% 0), length.out = 5L), at, character(1))
      hit <- regmatches(body, regexec("^\\s*#\\|\\s*label:\\s*['\"]?([^'\"]+?)['\"]?\\s*$", body))
      hit <- Filter(length, hit)
      if (length(hit)) lab <- hit[[1]][[2]]
    }
    lab
  }, character(1))
}

.flowr_chunk_label <- function(head) {
  if (!nzchar(head)) {
    return("")
  }
  # ```{r label, ...}  or  ```{r, label = "x"}
  m <- regmatches(head, regexec("^\\s*`{3,}\\s*\\{[rR]([^}]*)\\}", head))[[1]]
  if (length(m)) {
    opts <- trimws(m[[2]])
    named <- regmatches(opts, regexec("label\\s*=\\s*['\"]([^'\"]+)['\"]", opts))[[1]]
    if (length(named)) return(named[[2]])
    first <- trimws(strsplit(sub("^,", "", opts), ",", fixed = TRUE)[[1]][1])
    return(if (!is.na(first) && nzchar(first) && !grepl("=", first, fixed = TRUE)) first else "")
  }
  # <<label, ...>>=
  m <- regmatches(head, regexec("^\\s*<<([^>]*)>>=", head))[[1]]
  if (length(m)) {
    first <- trimws(strsplit(m[[2]], ",", fixed = TRUE)[[1]][1])
    return(if (!is.na(first) && nzchar(first) && !grepl("=", first, fixed = TRUE)) first else "")
  }
  # # %% title
  m <- regmatches(head, regexec("^\\s*#\\s*%%\\s*(.*)$", head))[[1]]
  if (length(m)) {
    title <- trimws(sub("\\[.*\\]\\s*$", "", m[[2]]))
    return(if (nchar(title) > 24L) paste0(substr(title, 1L, 23L), "~") else title)
  }
  ""
}

# The names a list of flowR needs/symbols mentions, once each.
.flowr_need_names <- function(xs, hard_only = TRUE) {
  xs <- Filter(function(n) !(hard_only && isTRUE(n$soft)), xs %||% list())
  unique(vapply(xs, function(n) .flowr_symbol_name(n), character(1)))
}

.flowr_symbol_name <- function(s) {
  nm <- as.character(s$name %||% "?")
  switch(as.character(s$resource %||% "variable"),
    package = paste0("pkg:", nm),
    state = paste0("#", nm),
    file = paste0("file:", nm),
    nm)
}

# Shorten a comma list for a table cell.
.flowr_short_list <- function(x, max = 4L) {
  if (length(x) == 0) {
    return("")
  }
  if (length(x) > max) paste0(paste(x[seq_len(max)], collapse = ", "), ", +", length(x) - max)
  else paste(x, collapse = ", ")
}

.flowr_ints <- function(x) {
  if (is.null(x) || length(x) == 0) integer(0) else as.integer(unlist(x))
}

.flowr_notebook_object <- function(ans, file, folder, ran, recorded, files_mode) {
  cells <- ans$cells %||% list()
  n <- length(cells)
  idx <- seq_len(n)
  labels <- if (files_mode) {
    vapply(cells, function(cf) basename(as.character(cf$cell$file %||% "")), character(1))
  } else {
    .flowr_cell_labels(cells, file)
  }
  lines <- vapply(cells, function(cf) {
    c <- cf$cell
    if (files_mode || .flowr_is_ipynb(file %||% "") || is.null(c$from)) return("")
    if (identical(as.integer(c$from), as.integer(c$to %||% c$from))) as.character(c$from)
    else paste0(c$from, "-", c$to)
  }, character(1))
  reads <- vapply(cells, function(cf) .flowr_short_list(.flowr_need_names(cf$needs)), character(1))
  binds <- vapply(cells, function(cf) {
    # attaching a package also changes the search path; the package says it
    b <- Filter(function(e) !is.null(e$binds) &&
                  !(identical(e$binds$resource, "state") &&
                    startsWith(as.character(e$binds$name %||% ""), "search-path")),
                cf$effects %||% list())
    .flowr_short_list(unique(vapply(b, function(e) .flowr_symbol_name(e$binds), character(1))))
  }, character(1))
  state <- rep(NA_character_, n)
  for (s in ans$states %||% list()) {
    i <- as.integer(s$cell) + 1L
    if (i >= 1L && i <= n) state[[i]] <- as.character(s$state)
  }
  next_step <- rep(NA_character_, n)
  note <- rep(NA_character_, n)
  for (s in ans$nextSteps %||% list()) {
    i <- as.integer(s$cell) + 1L
    if (i >= 1L && i <= n) next_step[[i]] <- as.character(s$mark)
  }
  for (s in ans$texts$nextSteps %||% list()) {
    i <- as.integer(s$cell) + 1L
    if (i >= 1L && i <= n && nzchar(s$note %||% "")) note[[i]] <- as.character(s$note)
  }
  state_reason <- rep(NA_character_, n)
  for (s in ans$texts$states %||% list()) {
    i <- as.integer(s$cell) + 1L
    if (i >= 1L && i <= n) state_reason[[i]] <- as.character(s$reason %||% NA)
  }
  df <- data.frame(cell = idx, label = labels, lines = lines, reads = reads,
                   binds = binds, state = state, next_step = next_step, note = note,
                   stringsAsFactors = FALSE)
  attr(df, "state_reason") <- state_reason
  plus1 <- function(x) .flowr_ints(x) + 1L
  failures <- .flowr_texts(ans$texts$failures) %||%
    .flowr_failure_texts(ans$failures, labels, files_mode)
  hazards <- .flowr_texts(ans$texts$hazards) %||%
    vapply(ans$hazards %||% list(), function(h) sprintf("%s: %s (%s)",
      .flowr_unit(as.integer(h$cell) + 1L, labels, files_mode),
      .flowr_symbol_name(h$need %||% list()), h$kind %||% "hazard"), character(1))
  structure(list(
    source = if (files_mode) folder else file,
    units = if (files_mode) "files" else "cells",
    runner = unique(vapply(cells, function(cf) as.character(cf$cell$runner %||% NA), character(1))),
    cells = df,
    order = plus1(ans$order),
    runs_top_down = length(ans$failures %||% list()) == 0,
    failing = unique(vapply(ans$failures %||% list(), function(f) as.integer(f$cell) + 1L, integer(1))),
    failures = failures,
    hazards = hazards,
    links = .flowr_texts(ans$texts$links) %||% character(0),
    lacking = plus1(ans$lacking),
    orders = lapply(ans$orders %||% list(), plus1),
    first_order = if (length(ans$firstOrder)) plus1(ans$firstOrder) else NULL,
    more = isTRUE(ans$more),
    count = ans$count %||% NA,
    count_cut = ans$countCut,
    count_exact = ans$countExact,
    estimate = ans$estimate,
    possible = ans$possible,
    cycle = if (!is.null(ans$cycle)) plus1(ans$cycle$cells) else NULL,
    entry = ans$entry,
    affected = if (!is.null(ans$affected)) plus1(ans$affected) else NULL,
    ran = ran,
    recorded = recorded,
    raw = ans
  ), class = "flowr_notebook")
}

.flowr_texts <- function(x) {
  if (is.null(x)) NULL else as.character(unlist(x))
}

.flowr_unit <- function(i, labels, files_mode) {
  if (files_mode) {
    return(labels[[i]] %||% paste("file", i))
  }
  lab <- labels[[i]]
  if (nzchar(lab)) sprintf("cell %d (%s)", i, lab) else sprintf("cell %d", i)
}

# Failures in words when flowR gave none (a project's files).
.flowr_failure_texts <- function(failures, labels, files_mode) {
  vapply(failures %||% list(), function(f) {
    i <- as.integer(f$cell) + 1L
    what <- vapply(f$missing %||% list(), function(m) {
      prov <- .flowr_ints(m$providers) + 1L
      sprintf("%s%s", .flowr_symbol_name(m),
              if (length(prov)) paste0(" (from ", paste(vapply(prov, .flowr_unit, character(1),
                                                              labels = labels, files_mode = files_mode),
                                                       collapse = " or "), ")") else "")
    }, character(1))
    sprintf("%s needs %s first", .flowr_unit(i, labels, files_mode), paste(what, collapse = ", "))
  }, character(1))
}

#' @export
as.data.frame.flowr_notebook <- function(x, ...) {
  x$cells
}

# Glyphs for the printout: Unicode where the console speaks UTF-8, ASCII
# otherwise (escaped, so the sources stay ASCII).
.flowr_glyphs <- function() {
  if (isTRUE(l10n_info()[["UTF-8"]]) && !isTRUE(getOption("flowr.ascii"))) {
    list(ok = "\u2714", bad = "\u2718", warn = "!", go = "\u25b8", to = " \u2192 ",
         dot = "\u2022", ell = "\u2026")
  } else {
    list(ok = "v", bad = "x", warn = "!", go = ">", to = " -> ", dot = "*", ell = "~")
  }
}

# Colours for run states and next-step marks.
.flowr_mark_color <- function(mark) {
  switch(mark %||% "",
    "safe" = "32", "up to date" = "32",
    "strands" = "33", "stale" = "33", "edited" = "33", "repeated" = "33",
    "blocked" = "31", "missing" = "31", "out of order" = "31",
    "ran" = "90", "90")
}

#' @export
print.flowr_notebook <- function(x, color = .flowr_use_color(), ...) {
  gl <- .flowr_glyphs()
  b <- function(t) .flowr_ansi(t, "1", color)
  g <- function(t) .flowr_ansi(t, "90", color)
  df <- x$cells
  n <- nrow(df)
  unit <- if (identical(x$units, "files")) "file" else "cell"
  runner <- x$runner[!is.na(x$runner)]
  head <- sprintf("notebook %s | %d %s%s", basename(as.character(x$source)), n, unit,
                  if (n == 1) "" else "s")
  cat(b(head), if (length(runner) && unit == "cell") g(paste0("  (", paste(runner, collapse = ", "), ")")),
      "\n", sep = "")
  # the verdict first
  if (n == 0) {
    cat("  ", g("no code cells"), "\n", sep = "")
    return(invisible(x))
  }
  if (x$runs_top_down) {
    cat("  ", .flowr_ansi(paste(gl$ok, "runs top to bottom"), "32", color), "\n", sep = "")
  } else {
    nf <- length(x$failing)
    cat("  ", .flowr_ansi(sprintf("%s does not run top to bottom: %d %s%s fail%s", gl$bad, nf, unit,
                                  if (nf == 1) "" else "s", if (nf == 1) "s" else ""), "31", color),
        "\n", sep = "")
    if (!is.null(x$first_order)) {
      cat("  ", .flowr_ansi(paste0(gl$go, " runs in the order ", paste(x$first_order, collapse = gl$to)),
                            "32", color), "\n", sep = "")
    } else if (!is.null(x$cycle)) {
      cat("  ", .flowr_ansi(paste0(gl$bad, " no order runs every ", unit, ": ",
                                   paste(x$cycle, collapse = ", "), " need each other"), "31", color),
          "\n", sep = "")
    } else if (length(x$lacking)) {
      cat("  ", .flowr_ansi(paste0(gl$bad, " no order runs ", paste(x$lacking, collapse = ", "),
                                   ": they need what no ", unit, " provides"), "31", color),
          "\n", sep = "")
    }
  }
  count <- .flowr_order_count(x)
  if (!is.null(count)) cat("  ", g(count), "\n", sep = "")
  if (!is.null(x$entry)) cat("  ", g(paste0("entry point: ", x$entry)), "\n", sep = "")

  # the cells
  cat("\n", b(paste0(unit, "s")), "\n", sep = "")
  has_state <- any(!is.na(df$state))
  has_next <- any(!is.na(df$next_step))
  show_lines <- any(nzchar(df$lines))
  cols <- list(`#` = as.character(df$cell),
               label = ifelse(nzchar(df$label), df$label, "-"))
  if (show_lines) cols$lines <- ifelse(nzchar(df$lines), df$lines, "")
  cols$reads <- ifelse(nzchar(df$reads), df$reads, "-")
  cols$binds <- ifelse(nzchar(df$binds), df$binds, "-")
  if (has_state) cols$state <- ifelse(is.na(df$state), "-", df$state)
  if (has_next) cols$next_step <- ifelse(is.na(df$next_step), "-", df$next_step)
  if (unit == "file") names(cols)[names(cols) == "label"] <- "file"
  width <- vapply(names(cols), function(nm) max(nchar(c(nm, cols[[nm]]))), numeric(1))
  width <- pmin(width, 32)
  fit <- function(s, w) {
    s <- ifelse(nchar(s) > w, paste0(substr(s, 1, w - 1), gl$ell), s)
    formatC(s, width = -w)
  }
  shown <- sub("next_step", "next", names(cols), fixed = TRUE)
  cat("  ", g(paste(mapply(fit, shown, width), collapse = "  ")), "\n", sep = "")
  bad <- df$cell %in% x$failing
  for (i in seq_len(n)) {
    parts <- mapply(function(nm, w) {
      s <- fit(cols[[nm]][[i]], w)
      if (nm %in% c("state", "next_step")) .flowr_ansi(s, .flowr_mark_color(cols[[nm]][[i]]), color)
      else if (nm == "#" && bad[[i]]) .flowr_ansi(s, "31", color)
      else s
    }, names(cols), width)
    cat("  ", paste(parts, collapse = "  "), "\n", sep = "")
  }

  bullets <- function(title, items, mark, code) {
    if (length(items) == 0) return(invisible())
    cat("\n", b(title), "\n", sep = "")
    for (it in items) cat("  ", .flowr_ansi(mark, code, color), " ", it, "\n", sep = "")
  }
  bullets("problems", x$failures, gl$bad, "31")
  bullets("order hazards", x$hazards, gl$warn, "33")
  reasons <- attr(df, "state_reason")
  if (has_state) {
    off <- which(!is.na(df$state) & df$state != "up to date")
    bullets(if (isTRUE(x$recorded)) "session (from the recorded runs)" else "session",
            vapply(off, function(i) sprintf("%s is %s%s", .flowr_unit(i, df$label, unit == "file"),
                                            .flowr_ansi(df$state[[i]], .flowr_mark_color(df$state[[i]]), color),
                                            if (!is.na(reasons[[i]] %||% NA)) paste0(": ", reasons[[i]]) else ""),
                   character(1)), gl$dot, "33")
  }
  if (has_next) {
    safe <- df$cell[df$next_step %in% "safe"]
    cat("\n", b("next steps"), "\n", sep = "")
    if (length(safe)) {
      cat("  ", .flowr_ansi(gl$go, "32", color), " safe to run next: ", paste(safe, collapse = ", "), "\n", sep = "")
    } else if (all(df$next_step %in% "ran")) {
      cat("  ", .flowr_ansi(gl$ok, "32", color), " every ", unit, " ran; nothing is left to run\n", sep = "")
    }
    for (i in which(!is.na(df$note) & nzchar(df$note))) {
      cat("  ", .flowr_ansi(fit(df$next_step[[i]], 7), .flowr_mark_color(df$next_step[[i]]), color), " ",
          .flowr_unit(i, df$label, unit == "file"), " ", df$note[[i]], "\n", sep = "")
    }
  }
  if (!is.null(x$affected)) {
    bullets("affected by the change", if (length(x$affected)) paste(x$affected, collapse = ", ") else "none", gl$go, "36")
  }
  if (length(x$orders) > 1L || (length(x$orders) == 1L && !identical(x$orders[[1]], x$first_order))) {
    bullets("working orders", c(vapply(x$orders, paste, character(1), collapse = gl$to),
                                if (x$more) gl$ell), gl$dot, "90")
  }
  invisible(x)
}

# "1 order runs every cell (of 6 possible)", counting as precisely as flowR did.
.flowr_order_count <- function(x) {
  unit <- if (identical(x$units, "files")) "file" else "cell"
  num <- x$count_exact %||% if (!is.null(x$count_cut) && !is.null(x$estimate)) {
    paste0("~", format(signif(as.numeric(x$estimate), 3), big.mark = ","))
  } else if (!is.null(x$count_cut)) {
    paste0(">=", x$count)
  } else {
    x$count
  }
  if (is.null(num) || is.na(num)) {
    return(NULL)
  }
  one <- identical(as.character(num), "1")
  poss <- if (!is.null(x$possible)) sprintf(" (of %s possible)", format(x$possible, big.mark = ",")) else ""
  sprintf("%s order%s run%s every %s%s", num, if (one) "" else "s", if (one) "s" else "", unit, poss)
}

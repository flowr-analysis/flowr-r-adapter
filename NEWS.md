# flowr (development version)

* Targets flowR 2.17.22 (from 2.17.21); the shipped `inst/flowr-js` bundle is
  rebuilt accordingly.

# flowr 0.2.16

* Targets flowR 2.17.21 (from 2.17.9); the shipped `inst/flowr-js` bundle is
  rebuilt accordingly.
* New `flowr_notebook()` checks in which order the cells of a notebook run
  (R Markdown, Quarto, Jupyter with an R kernel, Sweave, and `# %%` scripts),
  built on flowR's `cell-order` query: what each cell reads and binds, whether
  the notebook runs top to bottom and which cells fail there, order hazards,
  and the orders that do run every cell (with their count). Cells are numbered
  from 1 and labelled with their chunk labels. Given the order a live session
  ran the cells in (`ran`) and the cells edited since (`edited`), it marks
  which results are stale and what running each cell next would do (`safe`,
  `strands`, `blocked`, `ran`); for a `.ipynb` the run history comes from its
  recorded execution counts. `changed` asks which cells a change affects, and
  `folder =` orders the scripts of a project instead.
* `flowr_lint()` gives readable messages for the linter rules new since flowR
  2.17.10: `notebook-cell-order` (a cell reads what only a later cell
  provides), `project-entry-point` (scripts depend on each other but nothing
  runs them) and `autoload-files` (code R runs on start-up, such as a
  `.Rprofile`). `flowr_lint_fix()` applies the `notebook-cell-order` quick fix,
  which reorders the cells of a notebook so it runs top to bottom.
* `flowr_lint_fix()` says when a quick fix overlapped another one and was
  skipped (run it again to apply it), rather than dropping it silently, and
  applies a fix that two findings share only once.
* `?query` documents the `cell-order` and `aliases` queries, and that a
  list argument of length one needs `I()` to stay an array.

# flowr 0.2.15

* Targets flowR 2.17.9 (from 2.16.7); the shipped `inst/flowr-js` bundle is
  rebuilt accordingly.
* `flowr_lint()` gives readable messages for the linter rules new in flowR
  2.17: `secret-exfiltration`, `process-state-in-session`, `call-contracts`
  (with the broken condition), `code-clones` (naming the other half of the
  pair) and `interactive-functions`.
* `flowr_help()` shows a function's contract (flowR 2.17's guards): the
  conditions a call has to meet, e.g. `is.character(x)` for `strsplit()`.
* `flowr_help()` marks required and forced arguments again. flowR reports
  them as a bit set (`props`) rather than `required`/`forced` flags, so every
  argument showed as "optional".
* `?query` documents the queries new in flowR 2.17: `taint`, `code-clones`,
  `ambient-access`, `inspect-fn-guards` and `data-columns`; all of them work
  through `query()`.

# flowr 0.2.14

* Targets flowR 2.16.7 (from 2.15.8); the shipped `inst/flowr-js` bundle is
  rebuilt accordingly.

# flowr 0.2.13

* Targets flowR 2.15.8 (from 2.13.8); the shipped `inst/flowr-js` bundle is
  rebuilt accordingly. The query surface and message protocol are unchanged.

# flowr 0.2.12

* Targets flowR 2.13.8 (from 2.13.3); the shipped `inst/flowr-js` bundle is
  rebuilt accordingly. The query surface is unchanged.
* Analysing a package-sized folder works again. Above a certain size flowR
  streams a reply in chunks rather than through `JSON.stringify`, and the
  chunked form writes its built-in-environment placeholder bare and leaves
  `RegExp` backslashes unescaped; both are now normalised before parsing, so
  `inspect_project()`, `flowr_lint()` and folder queries no longer fail with
  `lexical error: invalid char in json text`.
* A slice over a whole project reports its source lines again, and node
  locations are more complete everywhere. They now come from flowR's
  `location-map` query rather than a walk of the normalized AST: the walk only
  reached the node types the visitor had a branch for (on a two-file project it
  found 26 locations where the query reports 59), and the chunked form omits
  each node's `info`, so for a project-sized analysis the walk found no ids at
  all. Where both have an id they agree exactly, so this only ever adds
  locations; the walk stays as a fallback.
* Locations carry the file their line numbers are counted in as a `"file"`
  attribute, and a slice gains `$covered`, a data frame of `file` and `line`.
  Line numbers restart per file, so `$lines` alone could not tell line 42 of one
  file from line 42 of another --- slicing this package's own `R/` covers 994
  distinct file/line pairs that `$lines` collapsed to 512 numbers. Inline code
  reports `NA` rather than the scratch file flowR analysed it out of.
* Fixed three crashes in the AST visitor reachable on real project ASTs: an
  unnamed call (`spec$ensure(x)`) arrives without a `named` field and was an
  error rather than a descent into its `calledFunction`; a node carrying a
  location but no `info` broke the location map; and an access node without an
  `operator` stopped the walk.
* `flowr_locations()` returns an empty list instead of failing when an analysis
  yields no locations.

# flowr 0.2.11

* Targets flowR 2.13.3 (from 2.13.1); the shipped `inst/flowr-js` bundle is
  rebuilt accordingly. Upstream, the `dependencies` query dropped its
  `undeclared` and `unused` segments and `inspect_project()` gained an
  `environment` file role.
* Analysing more than ~10 kB no longer fails with `variable names are limited to
  10000 bytes`: the analysis cache keyed on the source text itself, and R caps a
  symbol at 10000 bytes. Entries are now keyed on a hash of the input.
* File cache entries fold in each file's size and mtime, so editing a file
  invalidates its analysis instead of serving a stale one.
* Large inputs are no longer quadratic: the socket reader, the id-to-location
  map, a slice's covered lines and `flowr_graph()`'s edge frames all re-copied
  their accumulator per step. A 12000-line script now slices in seconds.
* `request_timeout` is now a *no-progress* timeout, and scales with input size by
  `flowr.timeout_per_mb` seconds per megabyte (default 60). Timeout errors say
  which option to raise.
* Analysing a folder skips vendored and build directories (`renv/library`,
  `node_modules`, `.git`, `*.Rcheck`, ...), reporting what it skipped. Set
  `flowr.skip_dirs` to change the list.
* New `flowr.max_files` option (default 5000, 0 disables) refuses an accidental
  analysis of a huge tree up front.
* `flowr_status()` links the flowR version to its release notes, and now prints
  the command that gets a newer flowr instead of only advising an update.
* `flowr_locations()` keeps its shape (a named list) but is now ordered by node
  id.

# flowr 0.2.10

# flowr 0.2.9

# flowr 0.2.8

* Targets flowR 2.12.3 (from 2.11.1); the shipped `inst/flowr-js` bundle is
  rebuilt accordingly.
* `flowr_install()` now also obtains flowR's signature database, so `library()`
  and `::` exports (base R plus CRAN) resolve instead of flowR reporting
  `no sigdb`. The new `sigdb` argument selects which sets to fetch --- `"base"`
  (~1 MB), `"current"` (~24 MB, the default), `"history"` (~35 MB), `"all"` or
  `"none"` --- and defaults to the new `flowr.sigdb` option, so
  `options(flowr.sigdb = "none")` turns it off. The sets are non-redundant and
  mount together.
  The database is platform-independent, shared by every engine, and published
  beside the binaries with the same verification (checksum, plus a signature
  against the pinned key --- mandatory in secure mode). It is obtained
  independently of the engine, so an installed engine is left alone and
  `flowr_install(sigdb = "history")` just adds that set. Failing to obtain it
  warns rather than failing the install, and nothing is downloaded unless you
  ask: an analysis never fetches it. `flowr_status()` reports which sets are
  present and how they were verified.
* In an interactive session, `flowr_install()` now asks which signature-database
  sets to download when you pass no `sigdb` and have not set the `flowr.sigdb`
  option --- the choice spans ~35 MB, so it is worth a question. Passing the
  argument or setting the option settles it and is never asked about again, and
  unattended sessions never prompt.
* `flowr_status()` mentions a newer flowR or flowr release when one exists. It is
  silent when you are up to date, silent when it cannot check (offline, DNS
  failure, a rate-limited API), never errors or warns, and gives up after a few
  seconds rather than stalling a session. It asks at most once per session; set
  `options(flowr.check_updates = FALSE)` to never look.
* `flowr_uninstall()` gains `engine` and `sigdb` arguments mirroring
  `flowr_install()`, so you can select what to remove instead of clearing
  everything: `flowr_uninstall(engine = "none", sigdb = "history")` drops one
  database set, `flowr_uninstall(sigdb = "none")` removes only the engines. The
  default still removes everything, and `version = NULL` now applies the
  selection across every cached version.
* Printing a slice in colour now dims the parts of a *kept* line that do not
  contribute to it. A line survives slicing if any node touches it, so
  `a <- 1; b <- 2` sliced for `a` used to be shown whole, implying all of it was
  in the slice; `; b <- 2` is now dimmed. This applies to both `"diff"` and
  `"gray"`, which also underline the tokens the criteria point at.
* `slice()` gains two flowR 2.12 options. `include_callees = TRUE` continues a
  backward slice past a function-definition boundary, also pulling in the
  definition's binding and call sites (flowR ignores it for forward slices, so
  `slice()` warns instead of quietly returning an unchanged slice).
  `inline_sources = TRUE` inlines resolvable `source()` calls so the slice is a
  single self-contained script; calls that are cyclic or unresolvable are kept
  verbatim and reported in the new `inline_warnings` element.
* Targets flowR 2.13.1 (from 2.12.3); the shipped `inst/flowr-js` bundle is
  rebuilt accordingly. flowR 2.13's proper version-guessing solver and richer
  signature database (now tracking S3/S4 class ownership, so a package used
  only via a registered S3 method still counts as used) are exposed through
  the two new functions below.
* New `flowr_guess_versions()` wraps flowR's `guess-dep-versions` query: guesses
  the version range every dependency of a project must satisfy by combining
  declared constraints (`DESCRIPTION`, lockfiles, transitive requirements) with
  what the code actually calls, matched against the signature database (a
  parameter a function only gained in some version raises the lower bound).
  Returns a `flowr_guess` --- one row per dependency (`range`, `min_version`,
  `max_version`, `candidates`, `evidence`, ...) --- with a print method showing
  a runnable sample and linked package groups. `clean = TRUE` ignores declared
  constraints and guesses purely from usage; `date` caps candidates to
  releases available at a point in time; `explode = TRUE` produces concrete
  per-dependency version assignments; `disable_evidence` (flowR 2.13.1) drops
  individual evidence sources (e.g. `"signature"`) from consideration
  entirely. Needs the signature database installed (`flowr_install()`).
* New `flowr_help()` looks up a function the way `?fun`/`help()` does, but for
  any CRAN package --- installed or not --- straight from the signature
  database: parameters with defaults, exported/deprecated status, S3 dispatch,
  source location and rdrr.io/CRAN-mirror documentation links. An unqualified
  topic (`flowr_help("pivot_longer")`) is searched across every package like
  `help()` searches the attached library, resolving to the one hit or listing
  several like `apropos()`; `flowr_help(package = "dplyr")` gives a package
  overview. Needs the signature database installed; errors with that hint
  otherwise.
* The signature database now falls back to flowR's own upstream release (named
  in the `sigdb.remote.json` it ships) when the requested version has not been
  republished under this adapter's own releases yet --- flowR does not cut a
  new sigdb release for every version, so this is the common case, not an edge
  case. Verified against the sha256 flowR itself publishes; reported as
  checksum-level (flowR's release cannot carry this adapter's signature).
  Native binaries still need this adapter's own release, published separately
  (see `MAINTAINING.md`).

# flowr 0.2.7

# flowr 0.2.6

# flowr 0.2.5

# flowr 0.2.4

* New `flowr_lint()` runs flowR's linter and returns findings as a
  lintr-compatible data frame; `format = "sarif"`/`"github"`/`"jarl"` emit the
  machine-readable outputs that jarl produces. `flowr_lint_fix()` applies flowR's
  quick fixes (in place, or returning corrected code for a snippet).
* `flowr_installed()` is renamed to `flowr_is_installed()` (no alias is kept).
* `inspect_project()` now also reports the flowR version and a dependency
  summary, not just the analysed files.
* New `vignette("flowr-security")` explains binary integrity and how to turn on
  signature verification; `flowr_status()` points there when a binary is
  checksum-verified only.

# flowr 0.2.3

# flowr 0.2.2

# flowr 0.2.1

# flowr 0.2.0

A major (AI-assisted) rewrite of the adapter into a robust, engine-selectable
flowR client. flowR itself is unchanged; this package wraps it.

## High-level API

* `slice()`, `query()`, `dataflow()`, `flowr_overview()`, `inspect_project()`
  and `flowr_repl()` work with no manual setup, backed by a lazily created,
  reused default session (`library(flowr); slice(code, criterion)`).
* Slicing accepts several criteria at once, including flowR's `";"`-separated
  form (`"3@print;2@y"`), and warns when a criterion matches nothing.
* Project-aware commands default to the enclosing R project (a `DESCRIPTION`,
  an `.Rproj`, a git root, or a folder of `.R` files) and report the root they
  pick; `inspect_project()` summarises a project's files and their roles.
* `slice()` prints a colored git-style diff by default; `style = "gray"` dims
  unused lines and `style = "code"` shows just the slice. Colour honours
  `NO_COLOR` and `options(flowr.color = )`.
* `flowr_overview()` lists a script's libraries, sources, reads/writes, plots
  and tests, each with a slicing criterion; `flowr_graph()` /
  `flowr_as_igraph()` turn the dataflow or call graph into an igraph.

## Engines

* Interchangeable, selectable engines behind a small registry: `bundled`
  (flowR's JS+wasm shipped in the package, runs on your Node, no download),
  `binary` (self-contained native executable), `node` and `docker`. `auto`
  prefers a cached binary, then the bundle, then the binary.
* `flowr_install()`, `flowr_is_installed("all")`, `flowr_uninstall()` and
  `flowr_update()` (which also checks for a newer flowR) manage engines.
* `flowr_console()` hands the terminal to flowR's native REPL (history and tab
  completion); `flowr_console(r_access = TRUE)` also runs R via the r-shell
  engine. `flowr_watch()` re-runs a command when a file changes (flowR's
  `watch://`).

## Configuration and diagnostics

* `flowr_config()` shows the effective, grouped configuration (server-only and
  engine-specific settings are marked); `flowr_set_config()` changes settings
  for the session or persists them. Settings also resolve from
  `options(flowr.*)`, `FLOWR_*` environment variables and a JSON config file.
* `flowr_status()` reports the engine, backend, and the installed binary's
  verification state, age and hash. `flowr_log()` returns the flowR server log;
  `options(flowr.timing = TRUE)` prints per-command timings (with flowR's own
  phase breakdown) and `options(flowr.verbose = TRUE)` runs flowR verbosely.
* `flowr_bug_report()` opens a prefilled GitHub issue; `flowr_feedback()` opens
  the shared feedback form.

## Security

* Secure mode is on by default: the tree-sitter parser only (untrusted code is
  never handed to an R interpreter), loopback-only server connections, and no
  shell invocation (processes start from an argument vector).
* Downloaded binaries are SHA-256-verified before execution and, when a public
  key is pinned, signature-verified against it (openssl, no gpg needed); in
  secure mode signature verification cannot be silently disabled.

## Internals

* Rewritten socket protocol client with real timeouts, buffered reassembly, EOF
  detection and REPL streaming; bind-verified free-port selection.
* One warm server is reused across calls and analyses are cached per content, so
  repeated operations avoid re-spawning and re-analysis.
* Minimal footprint: only `jsonlite` and `sys` are required (`digest` and
  `openssl` are suggested, used only for verifying binary downloads). Extensive
  regression, functionality and resource-leak tests.
* Targets flowR 2.11.1, including the full query API and the REPL.

# flowr 0.0.3

# flowr 0.0.2

# flowr 0.0.1

* Added a `NEWS.md` file to track changes to the package.

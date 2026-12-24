# Contributing to imuGAP

Thank you for your interest in contributing to imuGAP! This document
explains how to develop, test, and propose changes to the package, as
well as the coding conventions, error handling standards, and CI
pipelines enforced across the repository.

------------------------------------------------------------------------

## Code of Conduct

All contributors are expected to be respectful and professional in all
interactions: issues, pull requests, code reviews, and discussions.
Constructive feedback is welcome; personal attacks and dismissive
language are not.

------------------------------------------------------------------------

## Reporting Bugs and Feature Requests

- **Bugs**: Use the [bug report
  template](https://github.com/ACCIDDA/imuGAP/issues/new?template=bug_report.yml).
  Provide a minimal reproducible example (reprex), session info, and
  operating system.
- **Features**: Use the [feature request
  template](https://github.com/ACCIDDA/imuGAP/issues/new?template=feature_request.yml).
  Explain the use case and how it connects to the `imuGAP` workflow
  (`canonicalize` -\> Stan sampling -\> prediction/summary).

------------------------------------------------------------------------

## Development Workflow & `just` Recipes

We use [`just`](https://github.com/casey/just) to automate development
tasks. The `justfile` serves as the **single authoritative reference**
for repository build, documentation, verification, and diagram actions
across both local development and GitHub Actions CI:

| Recipe | Description | Equivalent Base Command |
|----|----|----|
| `just` | Run standard validation pipeline: format, lint, docs, test | *(compound command)* |
| `just clean` | Clean up build, check, and rendered diagram artifacts | *(compound command)* |
| `just format` | Format R code using `air` | `air format .` |
| `just lint` | Lint R code and verify Rcpp export bindings | `air format . --check && Rscript -e "lintr::lint_package()" && just check-rcpp` |
| `just check-rcpp` | Check that Rcpp export bindings in `src/` are synchronized with Stan models | `Rscript -e "Rcpp::compileAttributes()" && git diff --exit-code src/RcppExports.cpp` |
| `just docs` | Regenerate roxygen documentation (`man/`, `R/globals.R`) | `Rscript -e "roxygen2::roxygenize()"` |
| `just install` | Install package into local R library | `R CMD INSTALL .` |
| `just demos [name=""]` | Reinstall, then run every demo in `demo/00Index` (or only the named one) | *(compound: install + `demo(..., ask = FALSE)`)* |
| `just test` | Run complete unit test suite via `testthat` / `devtools` | `Rscript -e "devtools::test()"` |
| `just test-fast` | Run tests, stopping on first failure | `Rscript -e "devtools::test(stop_on_failure = TRUE)"` |
| `just test-stan` | Run Stan harness tests on an R-only install (no full model compilation) | *(compound: stripped install + [`testthat::test_dir()`](https://testthat.r-lib.org/reference/test_dir.html))* |
| `just coverage` | Measure test coverage via `covr` | `Rscript -e "covr::package_coverage()"` |
| `just spell` | Check spelling across docs and vignettes via `spelling` | `Rscript -e "spelling::spell_check_package()"` |
| `just render` | Render all vignettes to HTML and PDF | `Rscript -e "rmarkdown::render(...)"` |
| `just diagrams` | Compile Mermaid source diagrams (`.mmd` to `.svg`/`.pdf`) | `mmdc -i ... -o ...` |
| `just site` / `just site-quick` | Fast build of `pkgdown` documentation site (no package reinstall) | `Rscript -e "pkgdown::build_site_github_pages(new_process = FALSE, install = FALSE)"` |
| `just site-full` | Full build of `pkgdown` site with package reinstallation (for updated data) | *(compound: install + site)* |
| `just site-preview [item=""] [port=8000]` | Preview pkgdown site on localhost (supports targeted item, e.g. `just site-preview imuGAP`) | `httpuv::runStaticServer(...)` |
| `just data-inputs` | Regenerate `*_sim` input datasets from raw simulation | `Rscript data-raw/DATASET.R` |
| `just data-fit` | Regenerate pre-computed Stan fits (`fit_sim` and its variants) | `Rscript data-raw/fit_data.R` |
| `just data` | Regenerate all package data (`data-inputs` + `data-fit`) | *(compound command)* |
| `just build` | Build package `.tar.gz` archive | `R CMD build --resave-data=best --compact-vignettes=both .` |
| `just check` | Check package archive | `R CMD check imuGAP_*.tar.gz --no-manual --no-tests` |
| `just check-cran` | Check package archive using strict CRAN settings | `R CMD check imuGAP_*.tar.gz --as-cran` |

------------------------------------------------------------------------

### Faster local builds

Compiling the Stan models dominates the build. Add `MAKEFLAGS=-j6` (or a
number that suits your cores and memory; each model needs a few GB) to
`~/.R/Makevars` to compile them in parallel. Test files also run in
parallel; set the `TESTTHAT_CPUS` environment variable to choose how
many.

### Stale compiled models

`make` does not track the generated Stan headers
(`src/stanExports_*.h`), so after you edit or pull changes to
`inst/stan/`, a rebuild can keep the old compiled models. Tests or
[`predict()`](https://rdrr.io/r/stats/predict.html) may then give wrong
results (for example, all zeros) even though the Stan source is correct.
Delete the compiled objects and rebuild:

``` sh
rm -f src/*.o src/*.so src/*.dll
just install
```

### Unoptimized compiled models

`devtools::load_all()` and `devtools::test()` compile with `-O0` by
default, which makes fitting more than ten times slower, and later
builds reuse those objects. The `just` recipes set
`PKG_BUILD_EXTRA_FLAGS=false` to avoid this. If you build outside
`just`, set it yourself, for example in `~/.Renviron`. Delete the
compiled objects, as above, to replace any unoptimized ones.

## Code Coverage and Spell Checking

### 1. Code Coverage (`covr`)

- Run `just coverage` to measure package test coverage.
- The CI workflow (`.github/workflows/test-coverage.yaml`) runs
  `covr::codecov()` on every pull request and uploads reports to
  Codecov.
- Aim to maintain high coverage (\>90%, targeting 100%) across all
  active R source files (`R/canonicalize.R`, `R/checkers.R`,
  `R/helpers.R`, `R/imuGAP.R`, `R/methods.R`, `R/options.R`).
- **Covered vs. Ignored Files (`.covrignore`)**:
  - `src/*.{cc,cpp,h}`: Generated C++ Stan headers and model exports
    compiled by `rstantools` from `inst/stan/*.stan`. They cannot be
    instrumented directly by `covr`; the underlying models are verified
    through integration tests
    ([`sampling()`](https://accidda.github.io/imuGAP/reference/sampling.md),
    [`predict()`](https://rdrr.io/r/stats/predict.html)).
  - `R/stanmodels.R`: Generated Stan model loader emitted by
    [`rstantools::rstan_config()`](https://mc-stan.org/rstantools/reference/rstan_config.html).
  - `R/flexstanr.R`: Generated backend integration shim emitted by
    [`flexstanr::use_flexstanr()`](https://accidda.github.io/flexstanr/reference/use_flexstanr.html).

### 2. Spell Checking (`spelling`)

- Run `just spell` to check spelling across all `.Rd` documentation,
  vignettes, and `README.md`.
- Legitimate technical terms, package names, author names, or domain
  vocabulary are maintained in `inst/WORDLIST`. Update the list with
  `Rscript -e "spelling::update_wordlist()"`.

------------------------------------------------------------------------

## Code Style, Linting, and Documentation

### 1. Formatting & Linting

- R code is formatted with `air` and linted with `lintr` (rules in
  `.lintr`).
- Maximum line length is **100 characters**.
- `R/stanmodels.R`, `R/flexstanr.R`, `inst/analysis/`, `inst/scripts/`,
  and `data-raw/` are excluded from linting because they are generated
  artifacts or standalone scratch scripts.

### 2. Tracked vs. Untracked Artifacts & Generated Files

- **Untracked Generated Files** (do not commit; rebuilt automatically
  during build/CI):
  - `R/globals.R` and `man/*.Rd` are produced by
    [`roxygen2::roxygenise()`](https://roxygen2.r-lib.org/reference/roxygenize.html)
    (via `roxygen2` and `roxyglobals`) and are untracked (#53).
    Regenerate them with `just docs`.
  - Pre-computed fitted data artifacts (`data/fit_sim*.rda`) are
    untracked and generated via `just data-fit`.
  - Diagram assets (`vignettes/figures/*.svg`,
    `vignettes/figures/*.pdf`, `vignettes/figures/*.png`) are generated
    from Mermaid `.mmd` files via `just diagrams`.
  - `R/flexstanr.R` is generated by
    [`flexstanr::use_flexstanr()`](https://accidda.github.io/flexstanr/reference/use_flexstanr.html).
- **Tracked Generated Files**:
  - `src/RcppExports.cpp` is generated by
    [`Rcpp::compileAttributes()`](https://rdrr.io/pkg/Rcpp/man/compileAttributes.html)
    and **must remain tracked in git**. When users install directly from
    GitHub (e.g. via `devtools::install_github()`,
    `remotes::install_github()`, or
    [`pak::pak()`](https://pak.r-lib.org/reference/pak.html)), R’s
    installer downloads only git-tracked files and invokes
    `R CMD INSTALL` without running developer-side attribute
    compilation. Tracking `src/RcppExports.cpp` ensures DLL symbols and
    module registration routines (`R_init_imuGAP()`) are present for
    compilation.
  - Synchronization of `src/RcppExports.cpp` with Stan models and Rcpp
    attributes is enforced automatically by `just check-rcpp` (run
    during `just lint` and CI) and by the unit test in
    `tests/testthat/test-rcpp_exports.R`.
- **Exported Datasets**: Document datasets with the `@name <data>` /
  `@docType data` idiom in `R/imuGAP-package.R`.

### 3. Roxygen Documentation Conventions

- **Explicit `@title` and `@description`**: Always provide explicit
  `@title` and `@description` tags in roxygen blocks rather than relying
  on roxygen2’s automatic inference from the initial paragraphs.
- **`data.table` and `@autoglobal`**: Functions performing calculations
  or non-standard evaluation with `data.table` should generally be
  marked with `@autoglobal` so that `roxyglobals` automatically
  registers referenced columns and symbols in `R/globals.R`.
- **Internal Functions**: Unexported helper functions should be tagged
  with `@keywords internal` and `@noRd` so they are fully documented in
  source code without generating unneeded `.Rd` manual files.
- **Casing & Punctuation for `@param` and `@return`**:
  - All `@param` descriptions should lead with a lowercase letter
    (e.g. `a [data.frame()]`, `integer vector`, `logical scalar; ...`).
  - Descriptions should end with a terminating period (`.`).
- **Parameter (`@param`) Formatting**:
  - **Types**: Explicitly state input types/classes using the minimal
    type that will work (e.g. `a [data.frame()]` rather than compound
    `[data.frame()] or [data.table()]`, `integer vector`,
    `an object of class \`imugap_fit\`\`).
  - **Flag Parameters**: Frame descriptions for boolean/logical flags as
    questions
    (e.g. `logical scalar; drop extraneous columns? (default: \`TRUE\`).`,`logical;
    allow \`NA\` values? (default: \`FALSE\`).\`).
  - **Defaults**: Standardize default value notation using
    `(default: <val>)`, e.g. `(default: 5L)`, `(default: "snapshot")`,
    `(default: NULL)`.
  - **Ellipsis (`...`)**: Document `...` explicitly as forwarded
    (`additional arguments passed to [target_fn()].`) or ignored
    (`additional arguments (currently ignored).`), or document forwarded
    dots via `@inheritDotParams <pkg>::<fn>`.
- **Return Value (`@return`) Formatting**:
  - Always document the return type and structure leading with
    `a <type>, ...explanation...` in lowercase
    (e.g. `a [data.table()], containing...`,
    `an object of class \`imugap_predict\`, wrapping…`,`a logical
    scalar, indicating whether…\`).
  - When multiple functions or methods share a common topic via
    `@rdname`, prefix each `@return` description with the specific
    function or method being documented (e.g. `for \`func_name()\`: a
    \[data.table()\], with…\`) so rendered Rd Value sections clearly
    disambiguate return values across functions.
  - For side-effect or validation functions, state invisible returns
    explicitly (e.g. `invisibly returns \`TRUE\` on success.\`).
  - For multi-element lists, use an indented markdown bullet list
    detailing element names in backticks and types.
- **External Generic Extensions (`@exportS3Method`)**:
  - When extending generics defined in external or suggested packages
    (e.g. [loo](https://mc-stan.org/loo/)), do not define redundant
    standalone generics in `imuGAP`.
  - Register methods with `@exportS3Method <pkg>::<generic>`
    (e.g. `@exportS3Method rstantools::log_lik`,
    `@exportS3Method loo::loo`).
  - Modern R ($`\ge 3.6.0`$) and `roxygen2` handle delayed method
    registration natively; avoid legacy `@rawNamespace` or
    `@exportS3Method NULL` workarounds.
- **Markdown Formatting**: `roxygen2` markdown mode is enabled
  (`Roxygen: list(markdown = TRUE)`). Prefer standard markdown syntax:
  - Use backticks for code identifiers, arguments, and return types
    (e.g. `` `locations` ``, `` `data.table` ``).
  - Use cross-reference markdown links (e.g. `[sampling()]`,
    `[flexstanr::stan_options()]`).
  - Use markdown lists, bold text, and tables rather than raw `\code{}`,
    `\link{}`, or `\tabular{}` Rd tags.

### 4. Roxygen Examples: Dual `@examplesIf` and `\donttest` Pattern

For computationally heavy functions (such as
[`sampling()`](https://accidda.github.io/imuGAP/reference/sampling.md)
or multi-draw [`predict()`](https://rdrr.io/r/stats/predict.html)):

- **Always combine `@examplesIf interactive()` with `\donttest{}`**:

  ``` r

  #' @examplesIf interactive()
  #' \donttest{
  #' data("locations_sim")
  #' data("observations_sim")
  #' data("populations_sim")
  #' st_opts <- stan_options(chains = 2, iter = 500)
  #' sampling(
  #'   observations_sim, populations_sim, locations_sim,
  #'   stan_opts = st_opts
  #' )
  #' }
  ```

- **Why both are necessary**:

  - `pkgdown` runs `\donttest{}` blocks during site builds;
    `@examplesIf interactive()` evaluates to `FALSE` during
    non-interactive batch builds, keeping site build time fast (~35
    seconds instead of \>25 minutes).
  - CRAN checks (`R CMD check --as-cran`) look for `\donttest{}` to skip
    lengthy runtime checks during package validation.
  - Interactive user sessions (`example(sampling)`) execute normally.

### 5. Modular Stan Architecture & Model Naming Convention

- **Modular Decomposition**: Stan models in `imuGAP` are designed
  modularly.
- Top-level Stan models directly in `inst/stan/` (and not Stan code in
  subdirectories) must remain concise assembly skeletons composed of
  `#include <subpath>.stan` directives for particular modular elements
  (`functions/`, `data/`, `transformed_data/`, `parameters/`, `model/`,
  `generated_quantities/`).
- Never inline full block contents or raw logic directly into top-level
  models in `inst/stan/`; keep component logic encapsulated in dedicated
  sub-files to facilitate reuse, maintainability, and clean diffs.
- **Top-Level Model Naming Convention**: Top-level Stan model files
  follow the naming convention `<time>_<offsets>_<link>.stan`:
  - `<time>`: Temporal basis formulation (e.g. `bspline`).
  - `<offsets>`: Hierarchical offset structure for nested population
    partitions (`static` for non-time varying, multi-layer populations,
    `single` for unpartitioned populations).
  - `<link>`: Link function implementation (e.g. `logit`, `probit`).
  - Examples: `bspline_static_logit.stan`, `bspline_single_logit.stan`,
    `bspline_static_probit.stan`, `bspline_single_probit.stan`.
- **Link Functions**: Modular link implementations are located in
  `inst/stan/functions/link/<link>.stan` (e.g. `logit.stan`,
  `probit.stan`) and define mathematical transformations `link_fn()`,
  `inv_link()`, `d_inv_link()`, and `d2_inv_link()`.
- **Options Interface
  ([`imugap_options()`](https://accidda.github.io/imuGAP/reference/imugap_options.md))**:
  - Option arguments adhere to the vector idiom where the first item is
    the default value (e.g. `time = c("bspline")`,
    `offsets = c("static")`, `link = c("logit", "probit")`,
    `solver = c("halley2", "direct", ...)`).
  - High-level options define a model template string
    (`<time>_<offsets>_<link>`, e.g. `"bspline_static_logit"`).
  - Resolution from high-level offset specification (`"static"`) to
    execution model name (`"static"` vs. `"single"`) happens dynamically
    inside
    [`sampling()`](https://accidda.github.io/imuGAP/reference/sampling.md)
    where the location tree hierarchy depth is known.
- **Stan Multi-Indexing & Slicing Idiom**:
  - Prefer open-ended slices (e.g. `:n_locs` from beginning to index,
    `(n_locs + 1):` from index to end, `:` for entire dimension) over
    redundant closed bounds (e.g. `1:n_locs`,
    `(n_locs + 1):(n_locs + n_parent_locs)`).
  - Open-ended slicing avoids redundant upper/lower bound expressions
    and prevents boundary discrepancies when partitioning packed blocks.

### 6. Vignette Voice, Plot Styling & Dark Mode Compatibility

To ensure vignettes provide clear, engaging, and robust guidance for
users:

- **Active Voice & Tone**: Write vignettes directly to the user in the
  active voice for actions (e.g. “You can fit the model to your data by
  calling
  [`sampling()`](https://accidda.github.io/imuGAP/reference/sampling.md)…”,
  “Configure your sampler with
  [`stan_options()`](https://accidda.github.io/flexstanr/reference/stan_options.html)…”).
  Avoid passive or impersonal constructions (e.g. avoid “Model fitting
  is executed via…”, “Calculations are performed by…”). When introducing
  visual presentations, diagrams, or rendered plots (describing
  something to see rather than an action the reader performs), introduce
  the visual directly (e.g. “The following diagram shows…”, “The
  following plot compares…”).
- **Solid Backgrounds**: In vignette setup chunks, specify
  `knitr::opts_chunk$set(dev.args = list(bg = "white"))`.
- **Thematic Inversion**: Disable automatic plot theme inversion with
  `if (requireNamespace("thematic", quietly = TRUE)) thematic::thematic_off()`.
- **Theme Styling**: Configure
  [`ggplot2::theme_set()`](https://ggplot2.tidyverse.org/reference/get_theme.html)
  with solid white backgrounds (`plot.background`, `panel.background`,
  `legend.background`) and black text (`text`, `axis.text`,
  `axis.title`, `plot.title`).
- **Coordinate System vs. Scale Limits**: Prefer ggplot2 coordinate
  system bounds (`coord_cartesian(xlim = ..., ylim = ...)`) over
  scale-based limits (`scale_*_continuous(limits = ...)`) when zooming
  or adjusting visible ranges. Scale limits discard data points outside
  the window (altering summary statistics, regressions, or ribbon
  clipping), whereas coordinate zooming retains all underlying data.

### 7. Vignette Mermaid Diagrams & Full PDF Support

Vignettes can include process workflows and structural diagrams defined
using Mermaid:

- **Source vs. Untracked Artifacts**: The fundamental tracked source
  artifact is the Mermaid specification in `vignettes/figures/*.mmd`.
  Generated image files (`vignettes/figures/*.svg`,
  `vignettes/figures/*.pdf`, `vignettes/figures/*.png`) are untracked
  (gitignored).
- **Automatic Compilation**: The recipe `just diagrams` (invoking `mmdc`
  / `@mermaid-js/mermaid-cli`) generates both SVG (for HTML/pkgdown) and
  PDF (for LaTeX pdflatex builds) prior to building docs, running R CMD
  check, or rendering vignettes.
- **Embedding**: Include diagrams in vignette `.Rmd` files via
  `knitr::include_graphics("figures/<name>.svg")`. Always list the SVG
  file under `resource_files:` in the YAML frontmatter so `pkgdown`
  copies and discovers the asset.
- **Dark Mode Styling**: Diagrams are styled independently from
  statistical plots. In `pkgdown/extra.css`,
  `html[data-bs-theme="dark"] .figure img[src$=".svg"]` applies a
  dark-mode filter inversion (`invert(0.88) hue-rotate(180deg)`)
  allowing the diagram to seamlessly blend with dark themes while
  maintaining crisp line and text contrast.
- **Flow Diagram Design Guidelines**:
  - Exclude step numbers from container box labels; sequential order is
    conveyed by diagram wiring.
  - Align primary container labels toward the top of each box.
  - Keep secondary detail text styling close in weight/color to the
    container title so that contrast remains clear under color scheme
    inversions.

### 8. Package Reinstallation & Vignette Data

Vignette chunks load data using `data(..., package = "imuGAP")`, which
resolves datasets from the **installed package library** rather than the
working directory. When troubleshooting vignette (and related `pkgdown`
site) issues associated with rendering package example data, if the fix
ends up being in the package data (`data-raw/DATASET.R` or
`data-raw/fit_data.R`), you must reinstall the package (`just install`
or `R CMD INSTALL .`) before re-rendering vignettes or rebuilding the
site with updated data (or use `just site-full`).

### 9. Demos

The `demo/` directory holds runnable worked examples, run with
`demo("<name>", package = "imuGAP")`. Demos complement vignettes: use
them for examples that depend on packages `imuGAP` only suggests (such
as `ggplot2`), or that define reusable helper functions you want users
to copy and adapt rather than call from the package API.

- **Index**: List every script in `demo/00Index` as
  `<name> <one-line description>`. `R CMD check` warns about unindexed
  demos.

- **Dependencies**: Declare every package a demo uses in `DESCRIPTION`.
  `R CMD check` scans demos for undeclared dependencies, and listing a
  package in `Suggests` is enough. Do not add a package to `Imports`
  only to support a demo. Guard each `Suggests`-only package at the top
  of the script, so users without it get a clear message:

  ``` r

  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop(
      "This demo requires the 'ggplot2' package; ",
      "install it with install.packages(\"ggplot2\").",
      call. = FALSE
    )
  }
  ```

- **Attaching packages**: `demo("<name>", package = "imuGAP")` does not
  attach `imuGAP`. It locates the installed script and runs it with
  [`source()`](https://rdrr.io/r/base/source.html), as if pasted into
  the console, so a demo can rely only on what it attaches itself. Call
  [`library()`](https://rdrr.io/r/base/library.html) for every package
  the demo uses, including
  [`library(imuGAP)`](https://accidda.github.io/imuGAP/), after the
  `Suggests` guards. (Without `package =`,
  [`demo()`](https://rdrr.io/r/utils/demo.html) searches only attached
  packages, so `demo("<name>")` fails in a fresh session.) Objects the
  demo creates, including sourced helper functions, remain in the user’s
  global environment afterwards.

- **Verification**: `R CMD check` and CRAN never run demos, so breakage
  is silent. [`demo()`](https://rdrr.io/r/utils/demo.html) runs the copy
  in the installed package library, so use `just demos` (or
  `just demos <name>`), which reinstalls the package and runs each demo
  with `ask = FALSE`, before opening a PR.

- **Data and run time**: Use bundled datasets via
  `data(..., package = "imuGAP")`. Keep demos fast (under about a
  minute). Prefer [`predict()`](https://rdrr.io/r/stats/predict.html) on
  a target sized to what the demo shows over adding precomputed objects
  to `data/`.

- **Helper functions**: [`demo()`](https://rdrr.io/r/utils/demo.html)
  echoes every line it runs, comments included, so a long function
  definition buries the walkthrough. Put reusable helpers in
  `inst/helpers/` and [`source()`](https://rdrr.io/r/base/source.html)
  them (see [Shared Non-API
  Helpers](#id_10-shared-non-api-helpers-insthelpers)). Do not put
  helpers in `demo/`: every `.R` file there is treated as a demo and
  must be indexed.

- **Pauses**: When a demo produces several plots,
  [`demo()`](https://rdrr.io/r/utils/demo.html) already waits before
  each new plot page. To pause between sections, define a `pause()`
  function in the demo script:

  ``` r

  pause <- function() {
    if (interactive() && isTRUE(getOption("device.ask.default"))) {
      invisible(readline("\nPress <Return> to continue: "))
    }
  }
  ```

  [`demo()`](https://rdrr.io/r/utils/demo.html) sets
  `device.ask.default` to its `ask` argument while it runs, so `pause()`
  honors `demo(..., ask = FALSE)` and never blocks non-interactive runs
  (`just demos`, CI).

- **Style**: Demos are linted and formatted like package code
  (`just format`, `just lint`). Start each script with a comment block
  giving its purpose and how to run it.

### 10. Shared Non-API Helpers (`inst/helpers/`)

Some code is useful to demos, vignettes, and users, but is intentionally
not package API, for example plotting helpers that depend on `ggplot2`,
which `imuGAP` only suggests. Keep such code in `inst/helpers/<name>.R`:
it is installed with the package, so one file serves demos, vignettes,
and users who want to copy and adapt it.

- **Loading**: Demos and vignettes load helpers the same way:

  ``` r

  source(system.file(
    "helpers",
    "<name>.R",
    package = "imuGAP",
    mustWork = TRUE
  ))
  ```

  Do not use relative paths such as `../inst/helpers/...` (they depend
  on the working directory during builds), and do not keep shared
  helpers in `vignettes/` (not installed) or `demo/` (every `.R` file
  there is a demo).

- **Showing code in vignettes**: Use knitr code externalization instead
  of copying the code: a chunk with `code = readLines(system.file(...))`
  shows the whole file, while
  [`knitr::read_chunk()`](https://rdrr.io/pkg/knitr/man/read_chunk.html)
  with `## ---- label ----` markers lets a chunk named `label` show one
  section.

- **Dependencies**: Helpers assume their packages are already attached
  (e.g. via [`library(data.table)`](https://r-datatable.com),
  [`library(ggplot2)`](https://ggplot2.tidyverse.org)); the calling demo
  or vignette attaches them and guards any `Suggests`-only packages.
  Keep demo-only code, such as `pause()`, out of helpers.

- **Installed copy**:
  [`system.file()`](https://rdrr.io/r/base/system.file.html) resolves to
  the installed package, except under
  [`pkgload::load_all()`](https://pkgload.r-lib.org/reference/load_all.html)
  (which `pkgdown` builds use), where it points at the source `inst/`.
  Reinstall (`just install`) after changing a helper before rendering
  vignettes or running demos (`just demos` reinstalls automatically).

- **Style**: Helpers are linted and formatted like package code. Start
  each file with a comment block giving its purpose, required packages,
  and how to load it. Document functions with `#'` comments; `roxygen2`
  ignores `inst/`, so these produce no `.Rd` files.

------------------------------------------------------------------------

## Unit Testing Stan Include Components

Stan code in `imuGAP` is organized into modular include files in
`inst/stan/` (across `functions/`, `transformed_data/`, `model/`, etc.).
To ensure individual Stan elements function as intended in isolation, we
maintain a dedicated Stan unit testing suite in `tests/testthat/`.

### 1. Authoring Unit Tests for New Stan Include Files

When adding or refactoring Stan include files, create unit tests
following these guidelines:

- **Explicit Target Declaration & Pipelined Harness**: Declare
  `target <- "<subpath>.stan"` at the top of the test file, pass
  `target` to `skip_if_stan_unchanged(target)`, and assemble the model
  harness via `sprintf(...) |> compile_stan_harness()`.
- **Dynamic Expectations from Input Relationships**: Express test data
  dimensions and assertions dynamically using input variables and
  mathematical relationships (e.g. `length(x)`, `nrow(mat)`,
  `c(tail(lbounds, -1) - 1L, ubound)`, analytical closed forms) rather
  than hardcoding magic numbers repeatedly.
- **Test via `rstan` Deterministically**: Use the internal test helper
  `run_stan_harness()` (defined in `tests/testthat/helper-stan-test.R`),
  which executes
  [`rstan::sampling()`](https://mc-stan.org/rstan/reference/stanmodel-method-sampling.html)
  using `algorithm = "Fixed_param"`, `iter = 1`, `warmup = 0`,
  `chains = 1`, and a fixed random seed.
- **Direct Parameter Extraction & Auto-Reshaping**: `run_stan_harness()`
  optionally receives a parameter symbol/name
  (e.g. `run_stan_harness(model, data = ..., out_bounds)`) which
  extracts and reshapes the single-iteration draw to strip the leading
  singleton iteration dimension (returning a scalar, vector, matrix, or
  array directly).
- **Deterministic Verification**:
  - **Functions & Transformed Data**: Pass fixed deterministic test data
    in `data` and assign computed values to `generated quantities`
    variables for direct extraction and assertion with `expect_equal()`.
  - **Likelihood & Model Priors**: For files evaluating `target += ...`
    or `~`, use `run_stan_harness(..., return_fit = TRUE)` and evaluate
    `rstan::log_prob(fit, upars = c(0.0), adjust_transform = FALSE)`.
    Note that Stan’s sampling statement `~` drops normalization
    constants with respect to parameters, so test against unnormalized
    log-densities (e.g. `sum(dbinom(...) - lchoose(...))`).
  - **1D Array Wrapping**: Wrap 1D integer/numeric arrays in `data` with
    [`as.array()`](https://rdrr.io/r/base/array.html)
    (e.g. `obs_to_weights_bounds = as.array(1L)`) so Rstan does not
    collapse them into scalars.
- **Smart Change-Detection Caching**:
  - Guard every Stan test block with `skip_if_not_installed("rstan")`
    and `skip_if_stan_unchanged(target)`.
  - `compile_stan_harness()` skips on CRAN (`skip_on_cran()`), since
    each harness is a fresh C++ compile. Outside `devtools::test()` and
    `just test-stan`, set `NOT_CRAN=true` to run the harnesses.
  - In **local development**, `skip_if_stan_unchanged()` caches MD5
    hashes in [`tempdir()`](https://rdrr.io/r/base/tempfile.html) to
    skip model recompilation (~20–25s per model) when the tested Stan
    files have not changed.
  - During **full checks** (`R CMD check`, `_R_CHECK_PACKAGE_NAME_`, or
    `CI`), caching is completely bypassed; tests run unconditionally and
    do not read or write the local cache.

### 2. Stan Include Coverage Mapping

| Stan Subdirectory | Stan File / Module | Test File | Test Focus & Verification |
|:---|:---|:---|:---|
| **`functions/`** | `bounds_to_range.stan` | `test-stan-bounds_to_range.R` | Index segment calculation and validation for cumulative weight bounds |
|  | `layer_offsets.stan` | `test-stan-layer_offsets.R` | Multi-layer tree offset accumulation and hierarchical phi calculation |
|  | `lookups.stan` | `test-stan-lookups.R` | Column-major index flattening (`compute_cdf_lookup`, `compute_phi_lookup`) and bounds validation |
|  | `unrolled_dose_static_lambda.stan` | `test-stan-unrolled_dose.R` | Multi-dose CDF unrolling given schedule and rate $`\lambda`$ |
|  | `link/logit.stan`, `link/probit.stan` | `test-stan-link.R` | Link transformations (`link_fn`, `inv_link`, `d_inv_link`, `d2_inv_link`) and derivatives |
|  | `convenience.stan` | *(composite include)* | Tested via constituent sub-function unit tests |
| **`data/`** | `uncensored/`, `right/`, `left/` | *(composite includes)* | Modular observation data and weights definitions |
|  | `locations.stan`, `structural.stan` | *(composite includes)* | Structural indices and location hierarchy data |
| **`transformed_data/`** | `common_indices.stan`, `layer_phi_lookup.stan` | `test-stan-common_indices.R` | Structural integration for precomputed indices (`obs_map_*`, `cdf_lookup_*`, `phi_lookup_*`) |
|  | `layer_indices.stan` | `test-stan-layer_indices.R` | Multi-layer location bounds: `layer_bounds`, `parent_child_bounds`, `loc_layer_idx` |
|  | `single_phi_lookup.stan` | `test-stan-single_phi_lookup.R` | Single-location phi lookups (`phi_lookup_*`) via subdirectories |
| **`model/`** | `hierarchical_phi.stan` | `test-stan-hierarchical_phi.R` | Deterministic hierarchical observation probabilities against analytical formula |
|  | `single_phi.stan` | `test-stan-single_phi.R` | Deterministic single-location observation probabilities against analytical formula |
|  | `observation_likelihood.stan` | `test-stan-observation_likelihood.R` | Modular observation log-likelihoods (`uncensored/`, `right/`, `left/`) |

------------------------------------------------------------------------

## Validation Architecture, Defaults, and Type Safety

`imuGAP` enforces clear architectural boundaries for input validation
and parameter defaults to prevent defensive validation code sprawl:

### 1. Avoid Validation Code Sprawl

- **Boundary Validation**: Validate inputs at external, public entry
  points (such as
  [`canonicalize_observations()`](https://accidda.github.io/imuGAP/reference/canonicalize.md),
  [`canonicalize_populations()`](https://accidda.github.io/imuGAP/reference/canonicalize.md),
  [`canonicalize_locations()`](https://accidda.github.io/imuGAP/reference/canonicalize.md),
  [`imugap_options()`](https://accidda.github.io/imuGAP/reference/imugap_options.md),
  and
  [`sampling()`](https://accidda.github.io/imuGAP/reference/sampling.md)).
- **Contract Invariants**: Once data or options pass these entry
  boundaries, internal helpers and Stan model assemblers should rely on
  established invariants. Do not re-validate, re-check types, or
  defensively patch missing fields repeatedly throughout internal helper
  functions.
- **Internal Helper Invariants**: Unless internal functions are
  explicitly intended to perform argument validation (e.g. `check_*()`),
  they should assume they are passed valid values. Internal helpers
  behind validated public entry boundaries should not set defaults or
  perform [`match.arg()`](https://rdrr.io/r/base/match.arg.html)
  validation.

### 2. Explicit, Communicated Defaults

- **Signature Defaults for Public APIs**: Define defaults directly in
  formal function signatures for user-facing functions (e.g. `df = 5L`,
  `dose_schedule = c(1, 4)` in
  [`imugap_options()`](https://accidda.github.io/imuGAP/reference/imugap_options.md)).
  This makes default values immediately visible to users via
  documentation, IDE autocomplete, and
  [`args()`](https://rdrr.io/r/base/args.html). Internal helpers whose
  arguments are passed from validated entry boundaries should take
  explicit parameters without redundant defaults.
- **No Hidden Fallback Chains**: Avoid signatures with `NULL` defaults
  that hide actual defaults behind internal fallback expressions
  (e.g. `x %||% y %||% "default"`). The user should never have to
  inspect implementation code to discover what default value will be
  applied.

### 3. Type-Based Validation

- **Class & Type Invariants**: Favor structured classes (such as
  `imugap_options`, `imugap_fit`, `imugap_predict`, and canonical table
  attributes) over unvalidated lists.
- **Guarantee by Construction**: Validate typed structures at
  construction time so that presence and types of all required fields
  are guaranteed.
- **Eliminate Null-Coalescing (`%||%`)**: Do not use ad-hoc
  null-coalescing operators to paper over missing defaults or loose list
  structures. Use type-asserted constructors and explicit control flow
  instead.

------------------------------------------------------------------------

## Error Messages, Signaling Standards, and Unit Testing

All user-facing validation errors and warnings should follow these
standards:

### 1. Centralized Named Template Constants

- Define error and warning message format strings as constants at the
  top of each R file prefixed with `ERR_` or `MSG_`:

- Use named `{var}` placeholders (e.g. `{dose}`, `{sched_age}`,
  `{n_doses}`) rather than cryptic unnamed format specifiers to keep
  message definitions self-documenting:

  ``` r

  ERR_POP_DOSE_INCOMPATIBLE <- paste0(
    "dose {dose} requires age > {sched_age} (`dose_schedule[{dose}] == {sched_age}`), but ",
    "`populations` contains observations where all ages are <= {sched_age}; ",
    "use `subset(populations, dose == {dose} & age <= {sched_age})` or configure ",
    "`imugap_options(dose_schedule = ...)` to resolve invalid entries"
  )
  ERR_OPT_UNKNOWN_MODEL <- "`imugap_opts` unknown model '{model}'"
  ```

### 2. Signaling Functions: `stop_fmt_if` and `warn_fmt_if`

- Use internal helpers `stop_fmt_if()` and `warn_fmt_if()` for
  validation assertions, passing named arguments matching the `{var}`
  placeholders in the template:

  ``` r

  stop_fmt_if(
    length(invalid_obs) > 0L,
    ERR_POP_DOSE_INCOMPATIBLE,
    dose = k,
    sched_age = dose_schedule[k]
  )
  ```

- Use the parameter `n` to adjust the call stack offset so the error is
  attributed to the user’s top-level function call rather than internal
  helper functions.

- `stop_fmt_if()` raises `imugap_error`; `warn_fmt_if()` signals
  `imugap_warning` and still returns a logical flag. Both also inherit
  from base `error` or `warning`. Pass useful diagnostics as named
  arguments, including values not printed by the template (for example,
  `rows = which(invalid)` using 1-based indices in the caller’s input
  table).

- Consumers can catch these classes and use `condition$id` to identify
  the `ERR_*` or `MSG_*` template and `condition$fields` for raw named
  values. Non-reserved values are also available directly (for example,
  `condition$rows`). Use
  [`conditionMessage()`](https://rdrr.io/r/base/conditions.html) for
  display, not for parsing. The condition’s `message`, `call`, `id`, and
  `fields` names are reserved; arguments with those names are available
  only inside `condition$fields`. A literal template has `NA` as its
  `id`, so use a named template constant when callers need a stable
  identifier.

  ``` r

  observations <- data.frame(obs_id = "a", positive = NA_integer_, sample_n = 1L)
  err <- tryCatch(canonicalize_observations(observations), imugap_error = identity)
  err$id           # "ERR_CANNOT_HAVE_NA"
  err$fields$rows  # 1L
  ```

### 3. Error Message Unit Testing via `err_pattern`

- In unit tests (`tests/testthat/`), verify error and warning messages
  using the test helper `err_pattern(ERR_..., ...)`:

  ``` r

  expect_error(
    validate_dose_schedule(c(1L, 4L), wts_unmixed),
    err_pattern(ERR_POP_DOSE_INCOMPATIBLE, dose = 2L, sched_age = 4L)
  )
  ```

- **Wildcards and Partial Matches**: `err_pattern()` escapes all regex
  metacharacters in literal template text and substitutes specified slot
  values. Unsupplied or `NA`/`NULL` slots automatically match wildcards
  (`.+?`), allowing unit tests to assert on key parameter values while
  remaining resilient against minor phrasing changes.

### 4. Typography: Backticks vs. Single Quotes

Follow a strict convention when formatting error and warning strings:

- **Backticks (`` `code` ``)**: Use for formal R code symbols, argument
  names, function names, expressions, and classes:
  - `` `observations` must be a data.frame ``
  - `` `df` must be a single positive integer ``
  - `` `stan_opts` must be created by stan_options() ``
- **Single Quotes (`'value'`)**: Use for user-supplied string values,
  column names, model names, or discrete inputs:
  - `column '{col}' cannot contain NA values`
  - `unknown model '{model}'`
  - `'{arg}' must be numeric`

### 4. Markdown List Formatting Standards

To ensure clean rendering across GitHub, `pkgdown`, and Pandoc HTML/PDF
engines:

- **Preceding Blank Lines**: Always separate preceding introductory text
  from lists with an empty blank line (`\n\n`). Never start a list
  immediately on the line following a colon or text.
- **Consistent Indentation & Sub-Lists**: Indent sub-lists by 2 or 4
  spaces and use consistent bullet styling (`-`). Avoid mixing
  unindented numbered sequences under unordered list items.
- **Multi-Line Continuation Margin**: When list items span multiple
  lines, align continuation lines with the item text margin (e.g. 2
  spaces for `-`, 3 spaces for `1.`).

------------------------------------------------------------------------

## Stan Backend and Dependencies

- **`flexstanr`**: Portable Stan backend support is provided by the
  imported package `flexstanr (>= 0.2.0)`. The integration helper
  `R/flexstanr.R` is generated by
  [`flexstanr::use_flexstanr()`](https://accidda.github.io/flexstanr/reference/use_flexstanr.html).
- **`cmdstanr`**: An optional, non-CRAN `Suggests`. It is resolved in CI
  via **`Remotes: stan-dev/cmdstanr`** in `DESCRIPTION`.
- **Stan Stack Pinning**: **Do not** add the `stan-dev` r-universe as an
  extra repository in CI workflows: `pak` would then select dev builds
  of `StanHeaders`/`rstan`, which fail to compile against CRAN’s
  `RcppEigen` (#101). `Remotes` pins *only* `cmdstanr` while keeping the
  remainder of the Stan stack on CRAN.

------------------------------------------------------------------------

## Releases and CRAN Submission

Run these workflows from the Actions tab, on `main`:

1.  **`Release`**: publishes the source tarball for the version in
    `DESCRIPTION` as the `v<version>-candidate` pre-release. It builds
    the documentation, diagrams, fitted data and vignettes from scratch,
    and checks that the tarball installs. If the pre-release already
    matches the latest commit, it does nothing; otherwise it moves the
    tag and replaces the tarball. It fails if `v<version>` is already
    released from another commit.
2.  **`CRAN submission`** (type `CONFIRM`): runs `Release` as needed,
    checks that tarball with `--as-cran`, uploads the same file to CRAN,
    keeps a copy as the `v<version>-submitted` pre-release, and opens a
    tracking issue. The maintainer then confirms by email.
3.  **`Promote Release Candidate to Official Release`**: after CRAN
    accepts the package, turns the submitted tarball into the
    `v<version>` release.

To try the upload step without sending anything, run
`just submit-cran <tarball> --dry-run`.

------------------------------------------------------------------------

## Pull Request and CI Workflows

Every pull request triggers automated GitHub Actions workflows that
delegate directly to `justfile` recipes for build, documentation, and
validation:

1.  **`R-CMD-check`**: Runs `R CMD check --as-cran` across Ubuntu,
    macOS, and Windows on R release, oldrel, and devel (9 jobs), using
    shared build artifacts from `just data-fit`, `just diagrams`, and
    `just docs`. A separate `stan-tests` job runs `just test-stan`; the
    check jobs skip the Stan harness tests. On pull requests the check
    jobs also skip the vignettes, which `pkgdown` renders; pushes to
    `main` run the full check.
2.  **`lint`**: Runs `just lint` (verifying `air format . --check` and
    [`lintr::lint_package()`](https://lintr.r-lib.org/reference/lint.html)).
3.  **`test-coverage`**: Computes code coverage with `covr` and uploads
    results to Codecov.
4.  **`pkgdown`**: Builds the documentation site and confirms that all
    vignettes compile cleanly. Deployed to GitHub Pages upon push to
    `main` and published releases.

All checks must pass before merging.

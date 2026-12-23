## Submission Notes for imuGAP 0.3.0

This is a minor release, updating 0.2.0. See `NEWS.md` for the full list of changes. In brief:

* A correction now targets agreement between each parent location's coverage and the
  population-weighted coverage of its sublocations.
* Predictions can cover age ranges, and new methods support leave-one-out cross-validation.
* There are breaking changes (saved fits, `imugap_options()` arguments, prediction output
  columns, and removed example datasets), listed first in `NEWS.md`.

## Test environments

Continuous integration (GitHub Actions), each run with `R CMD check --as-cran`:

- ubuntu-latest, R release / oldrel
- macos-latest, R release / oldrel
- windows-latest, R release / oldrel

Local:

- x86_64-pc-linux-gnu (Ubuntu), R 4.5.1

## R CMD check results

0 errors | 0 warnings

Notes:

* **Possibly invalid URLs** (local). The two `orcid.org` author links return status 403 to the
  automated check.
* **Compilation flags used** (Windows): `-Wa,-mbig-obj`. The compiled Stan models exceed the
  default Windows object file section limit, and this flag raises it.
* **Installed package size.** imuGAP is an `rstan`-based package: its compiled Stan models push
  the installed size above the usual threshold. The models are required for the package's core
  functionality.

The local run also reported a warning that the `checkbashisms` script is not installed, and a
note that HTML Tidy is not installed. Both concern that machine rather than the package.

Sampler-exercising examples are wrapped in `\donttest{}` with `@examplesIf interactive()` to keep
check time down.

## Downstream dependencies

None on CRAN currently.

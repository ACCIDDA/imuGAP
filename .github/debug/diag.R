# Temporary: log which imuGAP each vignette chunk sees. Sourced from inside each vignette.
local({
  log_state <- function(label) {
    lines <- c(
      sprintf("== %s :: %s (pid %d)", knitr::current_input(), label, Sys.getpid()),
      sprintf("  loaded: %s", "imuGAP" %in% loadedNamespaces())
    )
    if ("imuGAP" %in% loadedNamespaces()) {
      ns <- asNamespace("imuGAP")
      path <- getNamespaceInfo(ns, "path")
      lines <- c(
        lines,
        sprintf("  namespace path: %s (exists: %s)", toString(path), toString(dir.exists(path))),
        sprintf("  namespace exports: %d", length(getNamespaceExports(ns)))
      )
    }
    attached <- "package:imuGAP" %in% search()
    lines <- c(
      lines,
      sprintf("  attached: %s", attached),
      if (attached) sprintf("  attached objects: %d", length(ls("package:imuGAP")))
    )
    found <- find.package("imuGAP", quiet = TRUE)
    lines <- c(
      lines,
      sprintf("  find.package: %s", toString(found)),
      if (length(found)) sprintf("  contents: %s", toString(list.files(found))),
      if (length(found)) sprintf("  helpers: %s", toString(list.files(file.path(found, "helpers")))),
      sprintf("  libPaths: %s", toString(.libPaths()))
    )
    cat(lines, file = Sys.getenv("IMUGAP_DIAG_LOG"), sep = "\n", append = TRUE)
  }
  knitr::knit_hooks$set(imugap_diag = function(before, options, envir) {
    if (before) log_state(options$label)
    NULL
  })
  knitr::opts_chunk$set(imugap_diag = TRUE)
})

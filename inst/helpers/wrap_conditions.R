# Knitr helper for the `imuGAP` vignettes: break long messages, warnings, and
# errors across lines, so that rendered code blocks neither wrap nor scroll.
#
# Requires 'knitr'. Load it in a setup chunk with:
#
#   source(system.file(
#     "helpers", "wrap_conditions.R", package = "imuGAP"
#   ))

local({
  #' @param x the knitr output of one condition, each line prefixed by `comment`.
  #' @param comment the chunk's comment prefix.
  wrap <- function(x, comment, width = 80L) {
    prefix <- paste0(comment, " ")
    lines <- strsplit(x, "\n", fixed = TRUE)[[1L]]
    text <- ifelse(
      startsWith(lines, prefix),
      substring(lines, nchar(prefix) + 1L),
      lines
    )
    # long lines break first at their '; ' separators, as in `imuGAP` errors
    long <- nchar(text) > width - nchar(prefix)
    text[long] <- gsub("; ", ";\n", text[long], fixed = TRUE)
    text <- unlist(lapply(text, function(line) {
      if (nzchar(line)) strsplit(line, "\n", fixed = TRUE)[[1L]] else ""
    }))
    wrapped <- unlist(lapply(text, function(line) {
      if (nzchar(line)) {
        strwrap(line, width - nchar(prefix), exdent = 2L)
      } else {
        ""
      }
    }))
    paste0(paste0(prefix, wrapped, collapse = "\n"), "\n")
  }
  for (type in c("message", "warning", "error")) {
    local({
      default_hook <- knitr::knit_hooks$get(type)
      hook <- function(x, options) {
        default_hook(wrap(x, options$comment), options)
      }
      do.call(knitr::knit_hooks$set, stats::setNames(list(hook), type))
    })
  }
})

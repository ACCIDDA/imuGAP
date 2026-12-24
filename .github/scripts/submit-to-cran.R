#!/usr/bin/env Rscript
# Upload a built source tarball to CRAN's submission form, with cran-comments.md.
# Usage: Rscript submit-to-cran.R <tarball> [--dry-run]
# Needs `desc` and `httr`. The maintainer must confirm by email afterwards.

URL <- "https://xmpalantir.wu.ac.at/cransubmit/index2.php"

args <- commandArgs(trailingOnly = TRUE)
dry_run <- "--dry-run" %in% args
tarball <- setdiff(args, "--dry-run")
stopifnot(length(tarball) == 1L, file.exists(tarball))

# read the metadata from the tarball itself, so it matches what is uploaded
scratch <- tempfile()
utils::untar(tarball, files = "imuGAP/DESCRIPTION", exdir = scratch)
pkg <- desc::desc(file.path(scratch, "imuGAP", "DESCRIPTION"))
maintainer <- utils::as.person(pkg$get_maintainer())
name <- format(maintainer, include = c("given", "family"))
email <- maintainer$email
comments <- paste(readLines("cran-comments.md", warn = FALSE), collapse = "\n")

message("Submitting ", basename(tarball), " for maintainer ", name, ".")
if (dry_run) {
  message("Dry run: nothing was uploaded.")
  quit(save = "no")
}

upload <- httr::POST(
  URL,
  body = list(
    pkg_id = "",
    name = name,
    email = email,
    uploaded_file = httr::upload_file(tarball, "application/x-gzip"),
    comment = comments,
    upload = "Upload package"
  )
)
httr::stop_for_status(upload)

confirm <- httr::POST(
  URL,
  body = list(
    pkg_id = httr::parse_url(upload$url)$query$pkg_id,
    name = name,
    email = email,
    policy_check = "1/",
    submit = "Submit package"
  )
)
httr::stop_for_status(confirm)
if (!identical(httr::parse_url(confirm$url)$query$submit, "1")) {
  stop("CRAN did not accept the upload; see ", confirm$url, call. = FALSE)
}
message("Uploaded. Confirm the submission from the email CRAN sends the maintainer.")

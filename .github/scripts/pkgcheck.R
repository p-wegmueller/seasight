# Retain the full rOpenSci checks while handling pkgcheck's nested CI report.
# Upstream: https://github.com/ropensci-review-tools/pkgcheck/issues/444
report_dir <- ".pkgcheck"
dir.create(report_dir, showWarnings = FALSE)

cat("Installing dependencies (10-minute limit).\n")
status <- system2(
  "timeout",
  c("--kill-after=30s", "10m", "Rscript", ".github/scripts/pkgcheck-install.R")
)
if (status %in% c(124L, 137L)) {
  stop("Dependency installation exceeded 10 minutes; inspect the installation log.")
}
if (status != 0L) {
  stop("Dependency installation failed (exit status ", status,
       "); inspect the installation log.")
}
cat("Running full rOpenSci package checks.\n")

check <- pkgcheck::pkgcheck()
saveRDS(check, file.path(report_dir, "checks.rds"))

raw_md <- pkgcheck::checks_to_markdown(check, render = FALSE)
passed <- attr(raw_md, "checks_okay")
if (!is.logical(passed) || length(passed) != 1L || is.na(passed)) {
  stop("pkgcheck did not return a check status; inspect checks.rds.")
}

# Some pkgcheck versions return a list when continuous integration passes.
md <- unlist(raw_md, use.names = FALSE)
if (!is.character(md)) {
  stop("pkgcheck did not return a text report; inspect checks.rds.")
}
writeLines(md, file.path(report_dir, "full.md"))

separator <- match("---", md)
if (is.na(separator)) {
  stop("pkgcheck report has no summary separator; inspect full.md.")
}
summary_md <- head(md, separator - 1L)
writeLines(summary_md, file.path(report_dir, "summary.md"))
cat(summary_md, sep = "\n")

step_summary <- Sys.getenv("GITHUB_STEP_SUMMARY")
if (nzchar(step_summary)) {
  write(summary_md, file = step_summary, append = TRUE)
}
network_file <- check$info$network_file
if (length(network_file) == 1L && file.exists(network_file)) {
  file.copy(network_file, report_dir)
}

quit(status = as.integer(!passed))

# Run only in the disposable Ubuntu container used by pkgcheck.
configure_apt <- function(apt_dir) {
  config_dir <- file.path(apt_dir, "apt.conf.d")
  if (!dir.exists(config_dir)) {
    stop("pkgcheck dependency installation requires an APT-based container.")
  }
  sources <- c(
    file.path(apt_dir, "sources.list"),
    list.files(file.path(apt_dir, "sources.list.d"),
               pattern = "\\.(list|sources)$", full.names = TRUE)
  )
  for (f in sources[file.exists(sources)]) {
    lines <- readLines(f, warn = FALSE)
    updated <- lines
    for (host in c("archive.ubuntu.com", "security.ubuntu.com")) {
      updated <- gsub(paste0("http://", host, "/"),
                      paste0("https://", host, "/"), updated, fixed = TRUE)
    }
    if (!identical(lines, updated)) {
      writeLines(updated, f)
    }
  }
  writeLines(c(
    'Acquire::http::Timeout "20";',
    'Acquire::https::Timeout "20";',
    'Acquire::Retries "2";'
  ), file.path(config_dir, "99-seasight-ci"))
}

configure_apt("/etc/apt")
cat("APT configured: Ubuntu HTTPS mirrors, 20-second timeouts, two retries.\n")

report_dir <- ".pkgcheck"
dir.create(report_dir, showWarnings = FALSE)
Sys.setenv(PKGCACHE_HTTP_VERSION = "2")
pak::lockfile_create(
  "local::.",
  lockfile = file.path(report_dir, "pkg.lock"),
  dependencies = "all"
)
pak::lockfile_install(file.path(report_dir, "pkg.lock"))
usethis::use_build_ignore(report_dir)
pkgstats::ctags_install(sudo = TRUE)

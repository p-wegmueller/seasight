test_that("sa_batch_run executes and logs basic status rows", {
  out_dir <- fixture_tempdir("seasight-batch")

  fake_report <- function(y, outfile, ...) {
    writeLines(as.character(length(y)), outfile)
    invisible(list(report = outfile))
  }

  res <- sa_batch_run(
    series = list(a = 1:3, b = 4:8),
    out_dir = out_dir,
    resume = FALSE,
    report_fun = fake_report
  )

  expect_s3_class(res, "tbl_df")
  expect_equal(res$id, c("a", "b"))
  expect_equal(res$status, c("ok", "ok"))
  expect_true(all(res$ok))
  expect_true(all(file.exists(res$outfile)))

  log_file <- file.path(out_dir, "_sa_run_log.csv")
  expect_true(file.exists(log_file))
  log <- utils::read.csv(log_file, stringsAsFactors = FALSE)
  expect_equal(log$id, c("a", "b"))
  expect_true(all(c("ok", "status", "reason", "message", "outfile", "elapsed_seconds") %in% names(log)))
})

test_that("sa_batch_run supports resume skip behavior", {
  out_dir <- fixture_tempdir("seasight-batch-resume")

  fake_report <- function(y, outfile, ...) {
    writeLines("ok", outfile)
    invisible(list(report = outfile))
  }

  first <- sa_batch_run(
    series = list(a = 1:3, b = 4:6),
    out_dir = out_dir,
    report_fun = fake_report
  )
  expect_equal(first$status, c("ok", "ok"))

  resumed <- sa_batch_run(
    series = list(a = 1:3, b = 4:6),
    out_dir = out_dir,
    report_fun = fake_report,
    resume = TRUE
  )
  expect_equal(resumed$status, c("skipped", "skipped"))
  expect_true(all(resumed$ok))
})

test_that("path and message sanitizers are stable", {
  expect_equal(seasight:::.safe_path_id("bad:name/with*chars"), "bad_name_with_chars")
  expect_equal(seasight:::.safe_path_id("   "), "series")
  expect_equal(seasight:::.safe_path_id("CON"), "CON_")
  expect_equal(seasight:::.safe_path_id("bad\nname"), "bad_name")
  expect_equal(seasight:::.strip_ansi("\033[31mred\033[39m"), "red")
})

test_that("sa_batch_run records per-series timeouts", {
  skip_if_not_installed("callr")
  out_dir <- fixture_tempdir("seasight-batch-timeout")

  slow_report <- function(y, outfile, ...) {
    Sys.sleep(5)
    writeLines("late", outfile)
    invisible(list(report = outfile))
  }

  res <- sa_batch_run(
    series = list(slow = 1:3),
    out_dir = out_dir,
    resume = FALSE,
    timeout = 0.25,
    report_fun = slow_report
  )

  expect_false(res$ok)
  expect_equal(res$status, "timeout")
  expect_equal(res$reason, "timeout")
  expect_false(file.exists(res$outfile))
})

test_that("probe_case writes via report_fun and returns normalized path", {
  out <- tempfile("probe-case-", fileext = ".html")
  fake_report <- function(y, outfile, ...) {
    writeLines("ok", outfile)
    invisible(list(report = outfile))
  }

  p <- probe_case(1:12, outfile = out, verbose = FALSE, report_fun = fake_report)
  expect_true(file.exists(out))
  expect_equal(p, normalizePath(out, mustWork = FALSE))
})

test_that("sa_batch_run generates IDs for unnamed and partially named series", {
  fake_report <- function(y, outfile, ...) {
    writeLines(as.character(length(y)), outfile)
    invisible(list(report = outfile))
  }
  cases <- list(
    unnamed = list(1:3, 4:6),
    partial = stats::setNames(list(1:3, 4:6), c("given", ""))
  )

  for (name in names(cases)) {
    out <- sa_batch_run(
      series = cases[[name]],
      out_dir = fixture_tempdir(paste0("seasight-batch-ids-", name)),
      resume = FALSE,
      report_fun = fake_report
    )

    expect_identical(out$id, c("series1", "series2"))
    expect_identical(out$status, c("ok", "ok"))
    expect_true(all(file.exists(out$outfile)))
  }
})

test_that("metadata and copyable calls do not refit fitted models", {
  skip_if_not_installed("seasonal")
  m <- seasonal::seas(
    AirPassengers, x11 = "", arima.model = "(0 1 1)(0 1 1)",
    transform.function = "log", regression.aictest = NULL, outlier = NULL
  )

  testthat::local_mocked_bindings(
    seas = function(...) stop("Unexpected model refit"),
    .package = "seasonal"
  )
  testthat::local_mocked_bindings(
    .engine_used = function(m) "x11",
    .package = "seasight"
  )

  expect_silent(label <- seasight:::.transform_label(m))
  expect_identical(label, "log")
  expect_silent(call <- sa_copyable_call(m, x_expr = "AirPassengers"))
  expect_match(call, "AirPassengers", fixed = TRUE)
  expect_match(call, 'arima.model = "(0 1 1)(0 1 1)"', fixed = TRUE)
  expect_match(call, 'x11 = ""', fixed = TRUE)
})

test_that("la_fit_linear_models returns fitted models and results", {
  data("leafarea_sample", package = "leafareaR")

  fit <- la_fit_linear_models(leafarea_sample)

  expect_type(fit, "list")
  expect_true(all(c("data", "formulas", "models", "results") %in% names(fit)))
  expect_true(length(fit$models) > 0)
  expect_s3_class(fit$results, "data.frame")
})

test_that("la_linear_fitted_values returns observed fitted and residual columns", {
  data("leafarea_sample", package = "leafareaR")

  fit <- la_fit_linear_models(leafarea_sample)
  vals <- la_linear_fitted_values(fit, "lm_LW")

  expect_s3_class(vals, "data.frame")
  expect_true(all(c("observed", "fitted", "residual") %in% names(vals)))
  expect_equal(nrow(vals), nrow(fit$data))
})

test_that("la_linear_formulas returns named formulas", {
  forms <- la_linear_formulas()

  expect_type(forms, "list")
  expect_true(length(forms) > 0)
  expect_false(is.null(names(forms)))
  expect_true(all(vapply(forms, inherits, logical(1), what = "formula")))
})

test_that("la_mixed_formulas returns named formulas", {
  forms <- la_mixed_formulas(group_var = "species")

  expect_type(forms, "list")
  expect_true(length(forms) > 0)
  expect_false(is.null(names(forms)))
  expect_true(all(vapply(forms, inherits, logical(1), what = "formula")))
})

test_that("la_fit_mixed_models fits a simple mixed model", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("lmerTest")
  skip_if_not_installed("MuMIn")

  data("leafarea_sample", package = "leafareaR")

  fit <- la_fit_mixed_models(
    data = leafarea_sample,
    group_var = "species",
    formulas = list(
      lmm_LW = stats::as.formula("LA ~ LW + (1 | species)")
    )
  )

  expect_s3_class(fit, "la_mixed_fit")
  expect_true(all(c("data", "group_var", "formulas", "models", "results") %in% names(fit)))
  expect_true("lmm_LW" %in% names(fit$models))
  expect_s3_class(fit$results, "data.frame")
})

test_that("la_mixed_fitted_values and coefficients work for fitted mixed model", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("lmerTest")
  skip_if_not_installed("MuMIn")

  data("leafarea_sample", package = "leafareaR")

  fit <- la_fit_mixed_models(
    data = leafarea_sample,
    group_var = "species",
    formulas = list(
      lmm_LW = stats::as.formula("LA ~ LW + (1 | species)")
    )
  )

  vals <- la_mixed_fitted_values(fit, "lmm_LW")
  coefs <- la_mixed_coefficients(fit, "lmm_LW")

  expect_s3_class(vals, "data.frame")
  expect_true(all(c("observed", "fitted", "residual", "group") %in% names(vals)))

  expect_s3_class(coefs, "data.frame")
  expect_true(all(c("parameter", "estimate") %in% names(coefs)))
})

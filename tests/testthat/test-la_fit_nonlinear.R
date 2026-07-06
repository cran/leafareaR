test_that("la_nonlinear_specs returns a named specification list", {
  specs <- la_nonlinear_specs()

  expect_type(specs, "list")
  expect_true(length(specs) > 0)
  expect_false(is.null(names(specs)))
  expect_true("power_LW" %in% names(specs))
})

test_that("la_fit_nonlinear_models fits selected nonlinear model", {
  data("leafarea_sample", package = "leafareaR")

  fit <- la_fit_nonlinear_models(
    leafarea_sample,
    models = c("power_LW")
  )

  expect_s3_class(fit, "la_nonlinear_fit")
  expect_true(all(c("data", "specs", "models", "summary") %in% names(fit)))
  expect_true("power_LW" %in% names(fit$models))
  expect_s3_class(fit$summary, "data.frame")
})

test_that("la_nonlinear_fitted_values and coefficients work for fitted nonlinear model", {
  data("leafarea_sample", package = "leafareaR")

  fit <- la_fit_nonlinear_models(
    leafarea_sample,
    models = c("power_LW")
  )

  vals <- la_nonlinear_fitted_values(fit, "power_LW")
  coefs <- la_nonlinear_coefficients(fit, "power_LW")

  expect_s3_class(vals, "data.frame")
  expect_true(all(c("observed", "fitted", "residual") %in% names(vals)))

  expect_s3_class(coefs, "data.frame")
  expect_true(all(c("parameter", "estimate") %in% names(coefs)))
})

test_that("failed nonlinear specs are kept and evaluated as failed rows", {
  data("leafarea_sample", package = "leafareaR")

  custom_specs <- list(
    power_LW = la_nonlinear_specs()$power_LW,
    bad_model = list(
      model_name = "bad_model",
      equation = "LA = a * X",
      formula = LA ~ a * X,
      start = function(data) list(a = 1)
    )
  )

  fit <- la_fit_nonlinear_models(leafarea_sample, specs = custom_specs)

  expect_true(all(c("power_LW", "bad_model") %in% names(fit$models)))
  expect_null(fit$models[["bad_model"]])
  expect_true(all(c("power_LW", "bad_model") %in% fit$summary$model_id))
  expect_false(fit$summary$converged[fit$summary$model_id == "bad_model"])

  met <- la_evaluate_nonlinear_models(fit)
  expect_true(all(c("power_LW", "bad_model") %in% met$model_id))
  expect_true(all(is.na(met$RMSE[met$model_id == "bad_model"])))
})

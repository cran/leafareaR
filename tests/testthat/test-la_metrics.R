test_that("la_metric_table returns expected metric columns", {
  data("leafarea_sample", package = "leafareaR")

  fit <- la_fit_linear_models(leafarea_sample)
  vals <- la_linear_fitted_values(fit, "lm_LW")

  met <- la_metric_table(
    observed = vals$observed,
    predicted = vals$fitted,
    model_object = fit$models[["lm_LW"]]
  )

  expect_s3_class(met, "data.frame")
  expect_true(all(c("MSE", "RMSE", "MAE", "MAPE", "BIAS", "ABS_BIAS", "d", "r", "R2", "AIC", "BIC") %in% names(met)))
  expect_equal(nrow(met), 1)
})

test_that("la_evaluate_linear_models returns one row per fitted linear model", {
  data("leafarea_sample", package = "leafareaR")

  fit <- la_fit_linear_models(leafarea_sample)
  met <- la_evaluate_linear_models(fit)

  expect_s3_class(met, "data.frame")
  expect_true(all(c("model_id", "model_type", "RMSE", "MAE", "R2") %in% names(met)))
  expect_equal(nrow(met), length(fit$models))
  expect_true(all(met$model_type == "linear"))
})

test_that("la_evaluate_nonlinear_models works for selected nonlinear models", {
  data("leafarea_sample", package = "leafareaR")

  fit <- la_fit_nonlinear_models(leafarea_sample, models = c("power_LW"))
  met <- la_evaluate_nonlinear_models(fit)

  expect_s3_class(met, "data.frame")
  expect_true("power_LW" %in% met$model_id)
  expect_true(all(c("RMSE", "MAE", "R2") %in% names(met)))
})

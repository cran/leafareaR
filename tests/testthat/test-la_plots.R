test_that("la_plot_scatter returns a ggplot object", {
  data("leafarea_sample", package = "leafareaR")

  p <- la_plot_scatter(leafarea_sample, x = "L", y = "LA")

  expect_s3_class(p, "ggplot")
})

test_that("la_plot_scatter_set returns a named list of ggplot objects", {
  data("leafarea_sample", package = "leafareaR")

  plots <- la_plot_scatter_set(
    leafarea_sample,
    predictors = c("L", "W"),
    response = "LA"
  )

  expect_type(plots, "list")
  expect_true(all(c("L", "W") %in% names(plots)))
  expect_true(all(vapply(plots, inherits, logical(1), what = "ggplot")))
})

test_that("observed-predicted and residual plots return ggplot objects", {
  data("leafarea_sample", package = "leafareaR")

  fit <- la_fit_linear_models(leafarea_sample)
  vals <- la_linear_fitted_values(fit, "lm_LW")

  p1 <- la_plot_observed_predicted(vals$observed, vals$fitted, model_name = "lm_LW")
  p2 <- la_plot_residuals(vals$observed, vals$fitted, model_name = "lm_LW")
  p3 <- la_plot_residual_histogram(vals$observed, vals$fitted, model_name = "lm_LW")
  p4 <- la_plot_residual_qq(vals$observed, vals$fitted, model_name = "lm_LW")

  expect_s3_class(p1, "ggplot")
  expect_s3_class(p2, "ggplot")
  expect_s3_class(p3, "ggplot")
  expect_s3_class(p4, "ggplot")
})

test_that("la_matrixplot functions return selected data invisibly", {
  data("leafarea_sample", package = "leafareaR")

  grDevices::pdf(NULL)

  selected1 <- la_matrixplot(
    leafarea_sample,
    variables = c("L", "W", "LA"),
    hist = TRUE
  )

  selected2 <- la_matrixplot_default(leafarea_sample)

  grDevices::dev.off()

  expect_s3_class(selected1, "data.frame")
  expect_s3_class(selected2, "data.frame")
  expect_true(all(c("L", "W", "LA") %in% names(selected1)))
})

test_that("la_rank_models ranks evaluated linear models", {
  data("leafarea_sample", package = "leafareaR")

  fit <- la_fit_linear_models(leafarea_sample)
  met <- la_evaluate_linear_models(fit)
  ranked <- la_rank_models(met)

  expect_s3_class(ranked, "data.frame")
  expect_true("rank_simple" %in% names(ranked))
  expect_equal(nrow(ranked), nrow(met))
})

test_that("la_top_models returns requested number of rows", {
  data("leafarea_sample", package = "leafareaR")

  fit <- la_fit_linear_models(leafarea_sample)
  met <- la_evaluate_linear_models(fit)
  ranked <- la_rank_models(met)
  top2 <- la_top_models(ranked, n = 2)

  expect_s3_class(top2, "data.frame")
  expect_equal(nrow(top2), 2)
})

test_that("la_predict_from_results works with model name", {
  data("leafarea_sample", package = "leafareaR")

  fit <- la_fit_linear_models(leafarea_sample)
  pred <- la_predict_from_results(
    fit_object = fit,
    model_id = "lm_LW",
    newdata = leafarea_sample[1:5, c("L", "W", "LA")]
  )

  expect_s3_class(pred, "data.frame")
  expect_true("LA_pred" %in% names(pred))
  expect_equal(nrow(pred), 5)
})

test_that("la_predict_top_ranked works with ranking output", {
  data("leafarea_sample", package = "leafareaR")

  fit <- la_fit_linear_models(leafarea_sample)
  met <- la_evaluate_linear_models(fit)
  ranked <- la_rank_models(met)

  pred <- la_predict_top_ranked(
    ranked_table = ranked,
    fit_object = fit,
    rank_position = 1,
    newdata = leafarea_sample[1:5, c("L", "W", "LA")]
  )

  expect_s3_class(pred, "data.frame")
  expect_true("LA_pred" %in% names(pred))
  expect_equal(nrow(pred), 5)
})

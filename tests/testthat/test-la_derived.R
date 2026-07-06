test_that("la_create_derived creates selected derived variables", {
  x <- data.frame(
    L = c(10, 12),
    W = c(4, 5),
    LA = c(30, 42)
  )

  out <- la_create_derived(
    data = x,
    variables = c("LW", "L2", "W2", "L_plus_W"),
    keep_original = TRUE
  )

  expect_true(all(c("LW", "L2", "W2", "L_plus_W") %in% names(out)))
  expect_equal(out$LW, c(40, 60))
  expect_equal(out$L2, c(100, 144))
  expect_equal(out$W2, c(16, 25))
  expect_equal(out$L_plus_W, c(14, 17))
})

test_that("la_list_derived returns default derived variable names", {
  vars <- la_list_derived()

  expect_type(vars, "character")
  expect_true("LW" %in% vars)
  expect_true("L2" %in% vars)
  expect_true("W2" %in% vars)
})

test_that("la_validate_input standardizes required columns", {
  x <- data.frame(
    length_cm = c(10, 12, 15),
    width_cm = c(5, 6, 7),
    area_cm2 = c(32, 45, 61)
  )

  out <- la_validate_input(
    data = x,
    l_col = "length_cm",
    w_col = "width_cm",
    la_col = "area_cm2"
  )

  expect_s3_class(out, "data.frame")
  expect_named(out, c("L", "W", "LA"))
  expect_equal(nrow(out), 3)
})

test_that("la_validate_input removes invalid rows when requested", {
  x <- data.frame(
    L = c(10, NA, 0, 14),
    W = c(4, 5, 6, 7),
    LA = c(20, 30, 40, 50)
  )

  out <- la_validate_input(x)

  expect_equal(nrow(out), 2)
  expect_true(all(out$L > 0))
  expect_true(all(out$W > 0))
  expect_true(all(out$LA > 0))
})

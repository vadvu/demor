test_that("fert.approx fits all supported models on example data", {
  age <- seq(15, 45, 5)
  fx <- c(0.03, 0.10, 0.14, 0.12, 0.07, 0.03, 0.01)

  expected_names <- list(
    Hadwiger = c("a", "b", "c"),
    Gamma = c("R", "b", "c", "d"),
    Brass = c("c", "d", "w"),
    Beta = c("a", "b", "v", "tau.sq", "R")
  )

  for(model in names(expected_names)){
    res <- fert.approx(fx = fx, age = age, model = model, se = FALSE)

    expect_s3_class(res, "fert.approx")
    expect_equal(res$model$type, model)
    expect_named(res$model$params, expected_names[[model]])
    expect_true(all(is.finite(res$model$params)))
    expect_true(is.finite(res$model$rmse))
    expect_equal(nrow(res$predicted), length(age))
    expect_equal(res$predicted$age, age)
    expect_equal(res$predicted$fx, fx)
    expect_true(all(is.finite(res$predicted$fx.model)))
    expect_true(all(res$predicted$fx.model >= 0))
  }
})

test_that("predict.fert.approx returns predictions for new ages", {
  age <- seq(15, 45, 5)
  fx <- c(0.03, 0.10, 0.14, 0.12, 0.07, 0.03, 0.01)

  res <- fert.approx(fx = fx, age = age, model = "Hadwiger", se = FALSE)
  pred <- predict(res, age = 15:49)

  expect_equal(nrow(pred), 35)
  expect_equal(pred$age, 15:49)
  expect_named(pred, c("age", "fx.model"))
  expect_true(all(is.finite(pred$fx.model)))
})


test_that("fert.approx validates custom start length", {
  age <- seq(15, 45, 5)
  fx <- c(0.03, 0.10, 0.14, 0.12, 0.07, 0.03, 0.01)

  expect_error(
    fert.approx(fx = fx, age = age, model = "Gamma", start = c(1, 2, 3)),
    regexp = "Length of start does not match"
  )
})

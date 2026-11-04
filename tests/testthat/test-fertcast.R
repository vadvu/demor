make_fert <- function(ages = 15:49, years = 1960:2019, noise = 0) {
  d <- expand.grid(age = ages, year = years)
  mu <- 25 + 0.09 * (d$year - min(years))
  d$fx <- 0.085 * exp(-0.5 * ((d$age - mu)/5.2)^2)
  if (noise > 0) {
    set.seed(42)
    d$fx <- d$fx * exp(stats::rnorm(nrow(d), 0, noise))
  }
  d
}

test_that("the time index is zero in the jump-off year", {
  fc <- fertcast(make_fert(), nsim = 0)
  expect_equal(unname(fc$model$K[length(fc$model$K)]), 0)
  expect_equal(fc$model$joy, 2019)
})

test_that("the point forecast follows F(t+j) = A + b min(j, extrap) delta", {
  fc <- fertcast(make_fert(), nsim = 0)
  A <- fc$model$A; b <- fc$model$b; delta <- fc$model$delta
  for (j in c(1, 5, 7, 20)) {
    expect_equal(
      fc$fx$fx.hat[fc$fx$year == fc$model$joy + j],
      unname(pmax(A + b * min(j, 5) * delta, 0))
    )
  }
})

test_that("rates are frozen after extrap periods", {
  fc <- fertcast(make_fert(), nsim = 0)
  joy <- fc$model$joy
  expect_equal(fc$fx$fx.hat[fc$fx$year == joy + 5], fc$fx$fx.hat[fc$fx$year == joy + 30])
})

test_that("extrap = 0 reproduces the freeze rates benchmark", {
  d <- make_fert()
  fz <- fertcast(d, extrap = 0, nsim = 0)
  joy <- fz$model$joy
  expect_equal(fz$fx$fx.hat[fz$fx$year == joy + 20], fz$fx$fx.obs[fz$fx$year == joy])
})

test_that("fully observed cohorts are reproduced exactly and have no interval", {
  d <- make_fert(noise = 0.02)
  fc <- fertcast(d, nsim = 100)
  full <- fc$cf[fc$cf$last.age == max(d$age), ]
  expect_gt(nrow(full), 0)
  manual <- vapply(full$cohort, function(cc) {
    ages <- sort(unique(d$age))
    sum(d$fx[match(paste(ages, cc + ages), paste(d$age, d$year))])
  }, numeric(1))
  expect_equal(full$cf, manual)
  expect_equal(full$conf.low, full$cf)
  expect_equal(full$conf.high, full$cf)
  expect_equal(unname(full$obs.share), rep(1, nrow(full)))
})

test_that("the default horizon completes the youngest observed cohort", {
  d <- make_fert()
  fc <- fertcast(d, nsim = 0)
  expect_equal(max(fc$fx$year), 2019 + (max(d$age) - min(d$age)))
  expect_equal(max(fc$cf$cohort), 2019 - min(d$age))
  expect_equal(min(fc$cf$last.age), min(d$age))
})

test_that("five-year age groups are scaled by the age interval", {
  d <- expand.grid(age = seq(15, 45, 5), year = 1960:2019)
  d$fx <- 0.4 * exp(-0.5 * ((d$age - 27)/6)^2)
  fc <- fertcast(d, nsim = 0)
  expect_equal(fc$cf$cf[1], 5 * sum(0.4 * exp(-0.5 * ((seq(15, 45, 5) - 27)/6)^2)))
})

test_that("prediction intervals bracket the point forecast", {
  fc <- fertcast(make_fert(noise = 0.02), nsim = 500)
  fore <- fc$cf[fc$cf$last.age < max(fc$fx$age), ]
  expect_true(all(fore$conf.low <= fore$cf))
  expect_true(all(fore$conf.high >= fore$cf))
})

test_that("forecast rates are never negative", {
  d <- make_fert()
  d$fx[d$year > 2010 & d$age < 20] <- d$fx[d$year > 2010 & d$age < 20] * 0.1
  fc <- fertcast(d, nsim = 100)
  expect_true(all(fc$fx$fx.hat >= 0, na.rm = TRUE))
  expect_true(all(fc$fx$conf.low >= 0, na.rm = TRUE))
})

test_that("malformed input is rejected", {
  d <- make_fert()
  expect_error(fertcast(data.frame(age = 1, year = 1)), "columns")
  expect_error(fertcast(d[-5, ]), "one row per age-year")
  d2 <- d; d2$fx[3] <- NA
  expect_error(fertcast(d2), "NA")
  expect_error(fertcast(d[d$year >= 2017, ]), "fewer years")
  expect_error(fertcast(d, trend = 1), "at least 2")
})

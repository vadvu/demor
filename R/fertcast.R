#' Cohort fertility forecast by limited extrapolation
#'
#' Completes the fertility of birth cohorts that have not yet reached the end of
#' the reproductive age span, using the method of Myrskyla, Goldstein & Cheng
#' (2013): the age-specific trend observed over the last few years is allowed to
#' continue for a few more years and is then frozen.
#'
#' @param data Data frame in the long format with the columns `age`, `year` and
#'   `fx` (age-specific fertility rates for periods, i.e. calendar years).
#' @param n Numeric. Number of periods (years) to forecast. By default `NULL`,
#'   which forecasts just far enough to complete the youngest cohort that has at
#'   least one observed rate.
#' @param trend Numeric. Number of the last observations used to estimate the
#'   age-specific trend \eqn{b}. By default, `5` as in the original article.
#' @param extrap Numeric. Number of periods for which the trend is allowed to
#'   continue before the drift is set to zero. By default, `5`, the variant with
#'   the best forecast accuracy in the original article. `extrap = 0` gives the
#'   "freeze rates" benchmark and `extrap = Inf` an unlimited linear trend.
#' @param nsim Numeric. Number of simulated paths of \eqn{K} used for the
#'   prediction intervals. By default, `10000` as in the original article.
#'   `nsim = 0` skips the simulation and returns point forecasts only.
#' @param alpha Numeric. The level of uncertainty. By default, `alpha = 0.05`
#'   for 95% prediction intervals.
#' @param age.int Numeric. Width of the age interval of `fx`. By default `NULL`,
#'   which takes it from `age`.
#'
#' @details
#' Following Myrskyla et al. (2013), period fertility is written as
#' \deqn{F(t) = A + bK_t, \ \ \ K_t = K_{t-1} + \delta + \epsilon_t}
#' where \eqn{F(t)} is the vector of age-specific fertility rates in period
#' \eqn{t}, \eqn{A} is the age schedule of fertility in the last observed period
#' (the jump-off year), \eqn{b} is the vector of age-specific trends estimated
#' over the last `trend` observations, and \eqn{K_t} is a scalar time index that
#' equals zero in the jump-off year by construction.
#'
#' \eqn{K_t} is recovered for the last `trend` periods by regressing the residual
#' \eqn{F(t) - A} on \eqn{b}, and the drift \eqn{\delta} and the innovation
#' variance are estimated from that short series. The forecast keeps the drift
#' for `extrap` periods and sets it to zero afterwards, so that
#' \eqn{K_{t+j} = \min(j, \mathrm{extrap})\delta}. This is the balance the
#' authors strike between freezing the rates immediately, which ignores current
#' trends, and extrapolating them indefinitely, which is not credible over a
#' long horizon.
#'
#' Prediction intervals are obtained by simulation, as in the original article:
#' the drift is drawn from a normal distribution centred on \eqn{\delta}, the
#' shocks \eqn{\epsilon_t} are drawn from a normal distribution with the
#' estimated innovation variance, each path of \eqn{K} yields one age-period
#' fertility surface, and cohort fertility is read off its diagonal. Forecast
#' rates are truncated at zero.
#'
#' Completed fertility of cohort \eqn{c} is the sum of the rates that this cohort
#' experiences over the whole reproductive age span, taken from the observed part
#' of the surface where available and from the forecast part otherwise. The
#' column `obs.share` reports how much of it is observed, so that cohorts resting
#' mostly on the forecast can be treated with caution.
#'
#' In a systematic comparison of 20 methods on the Human Fertility Database this
#' method had the highest overall forecast accuracy, and it was one of only four
#' that consistently outperformed the naive freeze-rates benchmark, which is
#' available here as `extrap = 0` (Bohk-Ewald et al., 2018). Note, however, that
#' its prediction intervals were found to be too narrow in that comparison, as
#' was the case for most of the methods evaluated.
#'
#' @references
#' Myrskyla, M., Goldstein, J. R., & Cheng, Y. A. (2013). New Cohort Fertility Forecasts for the Developed World: Rises, Falls, and Reversals. *Population and Development Review*, *39*(1), 31-56. \doi{10.1111/j.1728-4457.2013.00572.x}
#'
#' Bohk-Ewald, C., Li, P., & Myrskyla, M. (2018). Forecast accuracy hardly improves with method complexity when completing cohort fertility. *Proceedings of the National Academy of Sciences*, *115*(37), 9187-9192. \doi{10.1073/pnas.1722364115}
#'
#' @seealso [tfr()] for the period total fertility rate, [tatfr()] for the
#'   tempo-adjusted total fertility rate and [fert.approx()] for fitting
#'   parametric fertility curves, which are meant for smoothing rather than for
#'   forecasting.
#'
#' @return A list with three components. `fx` is a data frame with the observed
#'   and forecast age-specific fertility rates by `age` and `year`, with the
#'   columns `fx.obs`, `fx.hat`, `conf.low` and `conf.high`. `cf` is a data frame
#'   with completed fertility by birth `cohort`, with the columns `cf` (the point
#'   forecast), `conf.low`, `conf.high`, `last.age` (the oldest age observed for
#'   that cohort, so `last.age == max(age)` marks the cohorts that are fully
#'   observed) and `obs.share` (the share of completed fertility that comes from
#'   observed rates). `model` is a list with the fitted quantities `A`, `b`,
#'   `K`, `delta`, `se.delta`, `sigma` and the settings `joy`, `trend`, `extrap`.
#'
#' @examples
#' age <- 15:49
#' year <- 2000:2019
#' d <- expand.grid(age = age, year = year)
#' # postponement: fertility falls at young and rises at older ages
#' d$fx <- 0.09 * exp(-0.5 * ((d$age - (26 + 0.1 * (d$year - 2000)))/5.5)^2)
#' fc <- fertcast(d, nsim = 200)
#' head(fc$cf)
#' @export
fertcast <- function(data, n = NULL, trend = 5, extrap = 5, nsim = 10000,
                     alpha = 0.05, age.int = NULL){

  ##### Checks
  `%notin%` <- Negate(`%in%`)
  if("year" %notin% colnames(data) | "age" %notin% colnames(data) | "fx" %notin% colnames(data)){
    stop("`data` should have the columns `age`, `year` and `fx`")
  }
  data <- data[order(data$year, data$age), ]
  ages <- sort(unique(data$age))
  years <- sort(unique(data$year))
  na <- length(ages)
  ny <- length(years)
  if(nrow(data) != na * ny){
    stop("`data` should have exactly one row per age-year combination")
  }
  if(any(is.na(data$fx))){
    stop("`fx` contains NA; interpolate or drop the incomplete years first")
  }
  if(is.null(age.int)){
    age.int <- if(na > 1) unique(diff(ages)) else 1
    if(length(age.int) > 1){
      stop("Age intervals in `age` are not equal, specify `age.int` explicitly")
    }
  }
  if(trend < 2){
    stop("`trend` should be at least 2 to estimate a trend")
  }
  if(ny < trend){
    stop("`data` has fewer years than `trend`")
  }

  joy <- max(years)
  Fmat <- matrix(data$fx, nrow = na)          # ages x years; data is sorted by year, then age
  last <- (ny - trend + 1):ny

  ##### Model: F(t) = A + b K_t
  A <- Fmat[, ny]                             # age schedule of the jump-off year
  yy <- years[last]
  b <- apply(Fmat[, last, drop = FALSE], 1,   # age-specific trend over the last `trend` years
             function(f) stats::coef(stats::lm(f ~ yy))[2])
  if(!all(is.finite(b)) || all(b == 0)){
    stop("The age-specific trend `b` could not be estimated (constant or non-finite `fx`?)")
  }
  # K_t from regressing the residual F(t) - A on b; K = 0 in the jump-off year
  K <- as.vector(crossprod(b, Fmat[, last, drop = FALSE] - A)/sum(b^2))
  names(K) <- yy

  ##### Drift and innovations of the random walk
  dK <- diff(K)
  delta <- mean(dK)
  sigma <- if(length(dK) > 1) stats::sd(dK) else 0
  se.delta <- sigma/sqrt(length(dK))

  ##### Horizon
  if(is.null(n)){
    n <- max(ages) - min(ages)                # enough to complete the youngest observed cohort
  }
  n <- as.integer(n)
  if(n < 0){
    stop("`n` should be non-negative")
  }
  fyears <- if(n > 0) (joy + 1):(joy + n) else integer(0)
  allyears <- c(years, fyears)

  ##### Point forecast
  Kfor <- if(n > 0) cumsum(ifelse(seq_len(n) <= extrap, delta, 0)) else numeric(0)
  Ffor <- if(n > 0) pmax(A + b %o% Kfor, 0) else matrix(numeric(0), nrow = na, ncol = 0)

  ##### Cohorts fully covered by the observed and forecast years
  cohorts <- seq(min(allyears) - min(ages), max(allyears) - max(ages))
  cohorts <- cohorts[vapply(cohorts, function(cc) all((cc + ages) %in% allyears), logical(1))]
  if(length(cohorts) == 0){
    stop("No cohort is fully covered by the observed and forecast years; increase `n`")
  }
  # linear index into the age x year surface, one column per cohort (the Lexis diagonal)
  idx <- vapply(cohorts, function(cc) match(cc + ages, allyears), numeric(na))
  lin <- (as.vector(idx) - 1)*na + rep(seq_len(na), length(cohorts))
  cf_of <- function(sur) colSums(matrix(sur[lin], nrow = na))*age.int

  cf <- cf_of(cbind(Fmat, Ffor))
  obs.n <- vapply(cohorts, function(cc) sum((cc + ages) <= joy), numeric(1))
  last.age <- ifelse(obs.n > 0, ages[pmax(obs.n, 1)], NA_real_)
  cf.obs <- vapply(seq_along(cohorts), function(i){
    if(obs.n[i] == 0) return(0)
    a.obs <- ages[seq_len(obs.n[i])]
    sum(Fmat[cbind(seq_len(obs.n[i]), match(cohorts[i] + a.obs, years))])*age.int
  }, numeric(1))

  ##### Simulated prediction intervals
  fx.low <- fx.high <- matrix(NA_real_, nrow = na, ncol = n)
  cf.low <- cf.high <- rep(NA_real_, length(cohorts))
  if(nsim > 0 && n > 0){
    sim.K <- matrix(NA_real_, nrow = nsim, ncol = n)
    sim.cf <- matrix(NA_real_, nrow = nsim, ncol = length(cohorts))
    for(s in seq_len(nsim)){
      K.s <- cumsum(ifelse(seq_len(n) <= extrap, stats::rnorm(1, delta, se.delta), 0) +
                      stats::rnorm(n, 0, sigma))
      sim.K[s, ] <- K.s
      sim.cf[s, ] <- cf_of(cbind(Fmat, pmax(A + b %o% K.s, 0)))
    }
    # F(x, t) is monotone in K for every age, so the quantiles of F follow from those of K
    Ka <- b %o% apply(sim.K, 2, stats::quantile, probs = alpha/2)
    Kb <- b %o% apply(sim.K, 2, stats::quantile, probs = 1 - alpha/2)
    fx.low  <- pmax(A + pmin(Ka, Kb), 0)
    fx.high <- pmax(A + pmax(Ka, Kb), 0)
    cf.low  <- apply(sim.cf, 2, stats::quantile, probs = alpha/2)
    cf.high <- apply(sim.cf, 2, stats::quantile, probs = 1 - alpha/2)
  }

  ##### Merging
  fx.findat <- rbind(
    data.frame(year = rep(years, each = na), age = rep(ages, ny),
               fx.obs = as.vector(Fmat), fx.hat = NA, conf.low = NA, conf.high = NA),
    if(n > 0){
      data.frame(year = rep(fyears, each = na), age = rep(ages, n),
                 fx.obs = NA, fx.hat = as.vector(Ffor),
                 conf.low = as.vector(fx.low), conf.high = as.vector(fx.high))
    }
  )
  fx.findat$fx.hat[fx.findat$year == joy] <- fx.findat$fx.obs[fx.findat$year == joy]

  cf.findat <- data.frame(
    cohort = cohorts, cf = cf, conf.low = cf.low, conf.high = cf.high,
    last.age = last.age, obs.share = cf.obs/cf
  )
  rownames(cf.findat) <- NULL

  return(
    list(
      fx = fx.findat,
      cf = cf.findat,
      model = list(A = A, b = b, K = K, delta = delta, se.delta = se.delta,
                   sigma = sigma, joy = joy, trend = trend, extrap = extrap)
    )
  )
}

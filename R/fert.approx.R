.fert_hadwiger <- function(pars, age){
  a = pars[1]; b = pars[2]; c = pars[3]
  fx.pred = (a*b/c)*(c/age)^(1.5) * exp(-b^2*(c/age + age/c - 2))
  fx.pred
}

.fert_gamma <- function(pars, age){
  R = pars[1]; b = pars[2]; c = pars[3]; d = pars[4]
  fx.pred = R*( 1/( gamma(b)*c^b ) ) * (age-d)^(b-1) * exp( -1*( (age-d)/c ) )
  fx.pred
}

.fert_brass <- function(pars, age){
  c = pars[1]; d = pars[2]; w = pars[3]
  fx.pred = c*(age - d)*(d+w-age)^2
  fx.pred
}

.fert_beta <- function(pars, age){
  a = pars[1]; b = pars[2]; v = pars[3]; tau.sq = pars[4]; R = pars[5]
  B = ((v-a)*(b-v)/tau.sq - 1)*((b-v)/(b-a))
  A = B*(v - a)/(b-v)
  fx.pred =  R*(1/beta(A, B)) * (b - a)^-(A+B-1) * (age-a)^(A-1) * (b-age)^(B-1)
  fx.pred
}

.fert_model_fun <- function(model){
  if(model == "Brass"){
    return(.fert_brass)
  }else if(model == "Hadwiger"){
    return(.fert_hadwiger)
  }else if(model == "Gamma"){
    return(.fert_gamma)
  }else if(model == "Beta"){
    return(.fert_beta)
  }
}

.fert_par_names <- function(model){
  if(model == "Brass"){
    return(c("c", "d", "w"))
  }else if(model == "Hadwiger"){
    return(c("a", "b", "c"))
  }else if(model == "Gamma"){
    return(c("R", "b", "c" ,"d"))
  }else if(model == "Beta"){
    return(c("a", "b", "v", "tau.sq", "R"))
  }
}

.fert_jacobian <- function(ffn, pars, age){
  eps <- sqrt(.Machine$double.eps)
  J <- matrix(NA, nrow = length(age), ncol = length(pars))
  for(i in 1:length(pars)){
    h <- eps * max(abs(pars[i]), 1)
    pars1 <- pars
    pars2 <- pars
    pars1[i] <- pars1[i] + h
    pars2[i] <- pars2[i] - h
    J[,i] <- (ffn(pars1, age = age) - ffn(pars2, age = age)) / (2*h)
  }
  colnames(J) <- names(pars)
  J
}

.fert_asymptotic <- function(ffn, pars, age, fx = NULL, vcov = NULL, alpha = 0.05){
  J <- .fert_jacobian(ffn = ffn, pars = pars, age = age)

  if(is.null(vcov)){
    fit <- ffn(pars, age = age)
    df <- length(age) - length(pars)
    sigma2 <- sum((fx - fit)^2) / df

    vcov <- tryCatch(
      sigma2 * solve(t(J) %*% J),
      error = function(e) NULL
    )
    if(is.null(vcov)){
      warning("Asymptotic variance-covariance matrix could not be estimated")
      vcov <- matrix(NA, nrow = length(pars), ncol = length(pars))
    }
    rownames(vcov) <- colnames(vcov) <- names(pars)
  }

  df <- if(is.null(fx)) Inf else length(age) - length(pars)
  tcrit <- if(is.infinite(df)) stats::qnorm(1-alpha/2) else stats::qt(1-alpha/2, df = df)
  se.pred <- sqrt(diag(J %*% vcov %*% t(J)))

  list(
    vcov = vcov,
    se.pred = se.pred,
    prc.low = ffn(pars, age = age) - tcrit * se.pred,
    prc.high = ffn(pars, age = age) + tcrit * se.pred
  )
}

#' Fertility models for ASFR approximation
#'
#' @param fx Numeric vector of age specific fertility rates.
#' @param age Numeric vector of ages.
#' @param model Character. Model name to be estimated. Now "Hadwiger", "Gamma", "Brass" and "Beta" are supported.
#' @param se Logical. Should variance for ASFR approximation be calculated. Default is `FALSE` for no uncertainty estimates.
#' @param se.method Character. Method for uncertainty estimation. Can be `"asymptotic"` (by default) or `"bootstrap"`.
#' @param start Numeric vector with user-specific values of parameters for optimization. Default is `NULL` (choose automatically)
#' @param alpha Numeric. Used if `se = TRUE`, the level of uncertainty. By default, `alpha = 0.05` for 95% CI.
#' @param bn Numeric. Used if `se = TRUE` and `se.method = "bootstrap"`, number of bootstrap samples. By default, `bn = 1000`.
#' @return A list of class `fert.approx` with two components: `model`, a list
#'   describing the fitted fertility model (`type`, fitted `params`, `rmse`,
#'   and, if `se = TRUE`, variance-covariance matrix `vcov` and parameter
#'   percentile intervals `prc`); and `predicted`, a data frame with observed
#'   and fitted age-specific fertility rates. When `se = TRUE`, `predicted`
#'   also includes standard errors and intervals.
#'
#' @details
#' This function runs least squares optimization (using default `optim`) of the selected fertility function with 1e-06 as tolerance parameter.
#'
#' \eqn{f_x} is age-specific fertility rate for age \eqn{x}.
#'
#' ## Hadwiger model
#' The model is as follows: \deqn{f_x = \frac{ab}{c} \frac{c}{x}^{3/2} exp[-b^2(\frac{c}{x}+\frac{x}{c}-2)]}
#' where \eqn{a,b,c} are estimated parameters that do not have demographic interpretation. Sometimes \eqn{c} is interpreted as mean age at childbearing.
#'
#' ## Gamma model
#' The model is as follows: \deqn{f_x = \frac{R}{\Gamma(b)c^b}(x-d)^{b-1} exp[-(\frac{x-d}{c})]}
#' where \eqn{R,b,c,d} are estimated parameters. \eqn{\Gamma} is gamma function. \eqn{R} can be interpreted as fertility level (TFR) and \eqn{d} as mean age at childbearing.
#'
#' ## Brass model
#' The model is as follows: \deqn{f_x = c(x-d)(d+w-x)^2}
#' where \eqn{c,d,w} are estimated parameters.
#'
#' ## Beta model
#' The model is as follows: \deqn{f_x = \frac{R}{B(A,C)}(\beta - \alpha)^{-(A+C-1)}(x-\alpha)^{(A-1)}(\beta-x)^{(B-1)}}
#' where \eqn{B(A, C)} is beta function, \eqn{R, \beta, \alpha} are estimated parameters, which can be interpreted as fertility level (TFR) and max and min age of childbearing respectively.
#' \eqn{A,C} are
#' \deqn{C = (\frac{(v - \alpha)(\beta - v)}{\tau^2} - 1)\frac{\beta - v}{\beta - \alpha}}
#' \deqn{A = C\frac{v-\alpha}{v - \beta}}
#' where \eqn{v, \tau^2} are estimated parameters, where \eqn{v} can be interpreted as mean age at childbearing. Thus, Beta model uses 5 parameters \eqn{R, \beta, \alpha, v, \tau^2}, where only \eqn{\tau^2} has no demographic interpretation.
#'
#' @references
#' Peristera, P., & Kostaki, A. (2007). Modeling fertility in modern populations. *Demographic Research*, *16*, 141-194.
#'
#' @export
#'
#' @examples
#' age <- seq(15, 45, 5)
#' fx <- c(0.03, 0.10, 0.14, 0.12, 0.07, 0.03, 0.01)
#' fit <- fert.approx(fx = fx, age = age, model = "Hadwiger", se = FALSE)
#' predict(fit, age = 15:49)
fert.approx <- function(fx, age, model, start = NULL, se = FALSE, se.method = c("asymptotic", "bootstrap"), alpha = 0.05, bn = 1000){

  ##### Checks

  if(length(age) != length(fx)){
    stop("age and fx do not have the same length")
  }
  if(!(model %in% c("Hadwiger", "Gamma", "Brass", "Beta"))){
    stop("model can be only 'Hadwiger', 'Gamma', 'Brass' or 'Beta'")
  }
  se.method <- match.arg(se.method)
  ffn <- .fert_model_fun(model)
  nms <- .fert_par_names(model)

  if(!is.null(start) & length(start) != length(nms)){
    stop("Length of start does not match the number of model parameters")
  }

  ##### Starting parameters

  if(!is.null(start)){
    first.pars <- start
  }else if (model == "Hadwiger"){
    first.pars <- c(tfr(fx, unique(diff(age))),
                    (max(fx)*mac(fx, age))/tfr(fx, unique(diff(age))),
                    mac(fx, age)) #a, b, c
  }else if(model == "Gamma"){
    first.pars <- c(tfr(fx, unique(diff(age))), 1, 1, min(age)) #R, b, c ,d
  }else if(model == "Brass"){
    first.pars <- c(1, min(age), max(age)-min(age)) #c, d, w
  }else if(model == "Beta"){
    first.pars <- c(min(age), max(age), mac(fx, age), mac(fx, age)+2, tfr(fx, unique(diff(age)))) #a, b, v, tau.sq, R
  }

  ##### Estimator

  estimate <- function(mf, pars, fx, age){

    objective <- function(pars, fx, age) {
      fx.pred <- mf(pars, age = age)
      sum((fx-fx.pred)^2)
    }

    m1 <- stats::optim(par = pars,
                       fn = objective, fx = fx, age = age,
                       control =  list(maxit = 1e6))
    m2 <- stats::optim(par = m1$par,
                       fn = objective, fx = fx, age = age,
                       control =  list(maxit = 1e6))

    while(m1$value - m2$value > 1e-06){
      m1 <- m2
      m2 <- stats::optim(par = m1$par,
                         fn = objective, fx = fx, age = age,
                         control =  list(maxit = 1e6))
    }
    m2
  }


  ##### Results

  est <- estimate(mf = ffn, first.pars, fx = fx, age = age)
  names(est$par) <- nms
  fx.model <- ffn(est$par, age = age)
  rmse <- sqrt(sum((fx.model - fx)^2) / (length(age) - length(est$par)))

  res <- list(
    model = list(
      type = model,
      params = est$par,
      rmse = rmse
    ),
    predicted = data.frame(age = age, fx.model = fx.model, fx = fx)
  )

  #### SE

  if(se == TRUE & se.method == "asymptotic"){
    asym <- .fert_asymptotic(ffn = ffn, pars = est$par, age = age, fx = fx, alpha = alpha)
    prc.pars <- cbind(
      prc.low = est$par - stats::qt(1-alpha/2, df = length(age) - length(est$par)) * sqrt(diag(asym$vcov)),
      prc.high = est$par + stats::qt(1-alpha/2, df = length(age) - length(est$par)) * sqrt(diag(asym$vcov))
    )
    rownames(prc.pars) <- nms

    res$model$vcov <- asym$vcov
    res$model$prc <- prc.pars
    res$model$se.method <- se.method
    res$model$alpha <- alpha
    res$predicted$se <- asym$se.pred
    res$predicted$prc.low <- asym$prc.low
    res$predicted$prc.high <- asym$prc.high

  }else if(se == TRUE & se.method == "bootstrap"){
    for(i in 1:bn){
      samplei <- sample(1:length(fx), length(fx), replace = TRUE)
      esti = estimate(mf = ffn, first.pars, fx = fx[samplei], age = age[samplei])$par
      if(i == 1){
        bootpars = matrix(esti, nrow = 1)
        bootpred = matrix(ffn(esti, age = age), ncol = 1)
      }else{
        bootpars = rbind(bootpars, esti)
        bootpred = cbind(bootpred, ffn(esti, age = age))
      }
    }
    vcov = stats::cov(bootpars)
    colnames(vcov) <- rownames(vcov) <- nms
    prc.pars = apply(bootpars, 2, stats::quantile, probs = alpha/2, na.rm = TRUE)
    prc.pars = t(rbind(prc.pars, apply(bootpars, 2, stats::quantile, probs = 1-alpha/2, na.rm = TRUE)))
    rownames(prc.pars) <- nms
    colnames(prc.pars) <- c("prc.low", "prc.high")
    se.pred = diag(stats::var(t(bootpred), na.rm = TRUE))^0.5

    res$model$vcov <- vcov
    res$model$prc <- prc.pars
    res$model$se.method <- se.method
    res$model$alpha <- alpha
    res$predicted$se <- se.pred
    res$predicted$prc.low <- apply(t(bootpred), 2, stats::quantile, probs = alpha/2, na.rm = TRUE)
    res$predicted$prc.high <- apply(t(bootpred), 2, stats::quantile, probs = 1-alpha/2, na.rm = TRUE)
  }

  class(res) <- "fert.approx"
  res
}

#' Predict from a fitted fertility approximation model
#'
#' @param object Object of class `fert.approx` returned by [fert.approx()].
#' @param age Numeric vector of ages for prediction. If `NULL`, fitted ages are used.
#' @param interval Logical. Should uncertainty intervals be returned? Intervals are available only if [fert.approx()] was called with `se = TRUE`.
#' @param alpha Numeric. Used if `interval = TRUE`, the level of uncertainty. By default, `alpha = 0.05` for 95% CI.
#' @param ... Ignored.
#'
#' @return A data frame with columns `age` and `fx.model`. If `interval = TRUE`,
#'   columns `se`, `prc.low`, and `prc.high` are also returned.
#'
#' @export
predict.fert.approx <- function(object, age = NULL, interval = FALSE, alpha = 0.05, ...){
  if(is.null(age)){
    age <- object$predicted$age
  }

  ffn <- .fert_model_fun(object$model$type)
  fx.model <- ffn(object$model$params, age = age)
  res <- data.frame(age = age, fx.model = fx.model)

  if(interval == TRUE){
    if(is.null(object$model$vcov)){
      warning("Intervals are available only if `fert.approx()` was called with `se = TRUE`")
    }else{
      asym <- .fert_asymptotic(
        ffn = ffn,
        pars = object$model$params,
        age = age,
        vcov = object$model$vcov,
        alpha = alpha
      )
      res$se <- asym$se.pred
      res$prc.low <- asym$prc.low
      res$prc.high <- asym$prc.high
    }
  }

  res
}

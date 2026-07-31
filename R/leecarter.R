#' Lee-Carter model
#'
#' @param data Dataframe in the long format with the following columns: `age`, `year`, `mx` (age specific mortality rates). For some types of `ktadj` argument `N` (population at age x) and `Dx` (number of deaths at age x) columns should also be presented.
#' @param n Numeric. Forecasted horizon
#' @param alpha Numeric. The level of uncertainty. By default, `alpha = 0.05` for 95% CI.
#' @param model Character. Model type for kt forecasting. Can be "RWwD" for random walk with drift (by default, for original Lee-Carter model) or "ARIMA" for ARIMA model which parameters are chosen automatically by `forecast::auto.arima()`.
#' @param ax_method Character. Method for ax calculation. Can be "classic" from original Lee-Carter model (by default), "last" or "last_smooth". See details.
#' @param bx_method Character. Method for bx calculation. Can be "classic" from original Lee-Carter model (by default) and "rotate" for rotating bx (Li et al., 2013).
#' @param boot Logical. Should bootstrap estimates for uncertainty be used? `FALSE` by default.
#' @param bn Numeric. Used if `boot = TRUE`, number of bootstrap samples. By default, `bn = 1000`.
#' @param ktadj Character. Type of `kt` adjustment. It can be set to 'none' (defaukt, no adjustment), 'Dmin', 'e0min', 'poisson' or 'edaggermin' (see Details). Note that 'Dmin' and 'poisson' require data on the age-specific number of deaths (`Dx` column in the data) and the age-specific population (`N` column in the data).
#' @param ... Optional. Additional arguments for [LT()] function.
#' @details
#' The \strong{`model`} argument specifies the forecasting method.
#' \itemize{
#'   \item `model ="RWwD"` – classic random walk option
#'   \item `model = "ARIMA"` for selecting a more complex time series model
#' }
#'
#' The \strong{`ax_method`} argument allows to control how `a_x` is calculated.
#' \itemize{
#'   \item `ax_method = "classic"` – classic option with the average of the logarithm of mortality rates (but there is so-called "jump-off bias").
#'   \item `ax_method = "last"` uses the logarithm of mortality for the last available year (as proposed in Lee & Miller, 2001).
#'   \item `ax_method = "last_smooth"` uses data for the last year with smoothing (see Ševčíková et al., 2016, p. 288).
#' }
#'
#' The \strong{`bx_method`} argument allows to control how `b_x` is calculated.
#' \itemize{
#'   \item `bx_method = "classic"` for the original method.
#'   \item `bx_method = "rotate"` for the rotational variant (see Li et al., 2013).
#' }
#'
#' With `bx_method = "rotate"`, `b_x` is rotated towards an ultimate age pattern \eqn{b_u(x)} once
#' life expectancy passes 80 years, the rotation being complete at \eqn{e_0^u = 102} years:
#' \deqn{w(t) = \frac{e_0(t) - 80}{e_0^u - 80}, \ \ \ w_s(t) = \left\{ 0.5 \left[ 1 + \sin\left( \frac{\pi}{2}(2w(t) - 1) \right) \right] \right\}^{p}}
#' \deqn{B(x,t) = \begin{cases} b_x, & e_0(t) < 80 \\ (1 - w_s(t))b_x + w_s(t)b_u(x), & 80 \le e_0(t) < e_0^u \\ b_u(x), & e_0^u \le e_0(t) \end{cases}}
#' with \eqn{p = 0.5} as in Li et al. (2013). Following that paper, life expectancy is first
#' projected with the standard Lee-Carter model, and \eqn{K(t)} is then re-fitted so that
#' \eqn{\log[m(x,t)] = a_x + B(x,t)K(t)} reproduces exactly that life expectancy. The rotation
#' therefore changes the projected age pattern of mortality, not the projected \eqn{e_0}: the
#' `ex0` component of the output is identical for `"classic"` and `"rotate"`, and the difference
#' shows up only in `mx`. Note that Li et al. (2013) trigger the rotation with two-sex combined life
#' expectancy, while `leecart()` models one population at a time and therefore uses its own
#' \eqn{e_0}. The `kt` component of the output remains the Lee-Carter \eqn{k_t} that the time
#' series model was fitted to, not the re-fitted \eqn{K(t)}.
#'
#' The \strong{`ktadj`} argument allows to control how `k_t` is calculated.
#' \itemize{
#'   \item `ktadj = "none"` for no adjustment.
#'   \item `ktadj = "Dmin"` for minimizing the deviance of predicted/actual annual deaths (as proposed in the original Lee-Carter paper). This method requires data on the age-specific number of deaths (`Dx` column in the data) and the age-specific population (`N` column in the data).
#'   \item `ktadj = "e0min"` for minimizing the deviance of predicted/actual life expectancy (as proposed in Lee & Miller, 2001).
#'   \item `ktadj = "poisson"` for minimizing the deviance from a Poisson model, where the dependent variable is the age-specific annual number of deaths (as proposed in Booth et al., 2002). This method requires data on the age-specific number of deaths (`Dx` column in the data) and the age-specific population (`N` column in the data).
#'   \item `ktadj = "edaggermin"` for minimizing the deviance of predicted/actual e-dagger (see [edagger()]) as proposed in Rabbi & Mazzuco, 2021.
#' }
#'
#' @references
#'
#' Booth, H., Maindonald, J., & Smith, L. (2002). Applying Lee-Carter under conditions of variable mortality decline. Population Studies, 56(3), 325-336. \doi{10.1080/00324720215935}
#'
#' Lee, R. D., & Carter, L. R. (1992). Modeling and forecasting US mortality. Journal of the American Statistical Association, 87(419), 659–671. \doi{10.1080/01621459.1992.10475265}
#'
#' Lee, R., & Miller, T. (2001). Evaluating the performance of the Lee-Carter method for forecasting mortality. Demography, 38(4), 537–549. \doi{10.1353/dem.2001.0036}
#'
#' Li, N., Lee, R., & Gerland, P. (2013). Extending the Lee-Carter Method to Model the Rotation of Age Patterns of Mortality Decline for Long-Term Projections. Demography, 50(6), 2037–2051. \doi{10.1007/s13524-013-0232-2}
#'
#' Rabbi, A. M. F., & Mazzuco, S. (2021). Mortality forecasting with the Lee-Carter method: Adjusting for smoothing and lifespan disparity. European Journal of Population, 37(1), 97-120. \doi{10.1007/s10680-020-09559-9}
#'
#' Ševčíková, H., Li, N., Kantorová, V., Gerland, P., & Raftery, A. E. (2016). Age-Specific Mortality and Fertility Rates for Probabilistic Population Projections. In R. Schoen (Ed.), Dynamic Demographic Analysis (Vol. 39, pp. 285–310). Springer International Publishing. \doi{10.1007/978-3-319-26603-9_15}
#'
#' @return A list with four components: `model`, the fitted time-series model
#'   used to forecast `kt`; `kt`, a data frame with historical and forecast
#'   mortality index values and confidence intervals; `ex0`, a data frame with
#'   observed, fitted, and forecast life expectancy at birth and confidence
#'   intervals; and `mx`, a data frame with observed, fitted, and forecast
#'   age-specific mortality rates and confidence intervals.
#' @examples
#' age <- 0:20
#' year <- 2000:2009
#' lc_data <- expand.grid(age = age, year = year)
#' lc_data$mx <- exp(-7 + 0.09 * lc_data$age - 0.02 * (lc_data$year - min(year)))
#' fit <- leecart(lc_data, n = 2)
#' head(fit$kt)
#' @import forecast dplyr tidyr splines
#' @export
leecart <- function(data, n = 10, alpha = 0.05, model = "RWwD", ax_method = "classic", bx_method = "classic", boot = FALSE, bn = 1000, ktadj = "none", ...){

  ##### Checks
  `%notin%` <- Negate(`%in%`)
  if("year" %notin% colnames(data) | "age" %notin% colnames(data) | "mx"  %notin% colnames(data)){
    stop("Please, prepare your data carefully")
  }else{
    data <- data %>% arrange(year, age)
  }
  if(any(data$mx == 0 | is.na(data$mx))){
    warning("0 are in mx vector, log-linear interpolation over age is done")
    for(y in unique(data$year)){
      rows <- which(data$year == y)
      mxy <- data$mx[rows]
      gaps <- which(mxy == 0 | is.na(mxy))
      if(length(gaps) == 0){
        next
      }
      if(length(gaps) == length(mxy)){
        data$mx[rows] <- 1e-5
        next
      }
      mxy[gaps] <- NA
      mxy <- exp(stats::approx(x = seq_along(mxy), y = log(mxy),
                               xout = seq_along(mxy), rule = 2)$y)
      mxy[!is.finite(mxy) | mxy <= 0] <- 1e-5
      data$mx[rows] <- mxy
    }
  }

  ##### Model
  Mx <- data %>% select(age, year, mx) %>% pivot_wider(names_from = year, values_from = mx) %>% select(-age) %>% as.matrix() %>% log()

  if(ax_method == "classic"){
    ax <- rowMeans(Mx)
    Mx <- Mx - ax
    svd_result <- svd(Mx)
    U <- svd_result$u # left singular vectors - age
    D <- svd_result$d # singular values
    V <- svd_result$v # right singular vectors - years

    bx <- U[,1]
    kt <- D[1] * V[,1]

    # Normalization
    bx.sum = sum(bx)
    kt <- kt * bx.sum
    kt <- kt - mean(kt) # kt sum = 0
    bx <- bx / bx.sum # bx sum = 1
  }else if (ax_method == "last"){
    ax = Mx[,ncol(Mx)]
    Mx <- Mx - ax
    svd_result <- svd(Mx)
    U <- svd_result$u # left singular vectors - age
    D <- svd_result$d # singular values
    V <- svd_result$v # right singular vectors - years

    bx <- U[,1]
    kt <- D[1] * V[,1]

    # Normalization
    bx.sum = sum(bx)
    kt <- kt * bx.sum
    kt <- kt - kt[length(kt)] # kt = 0 in the last year
    bx <- bx / bx.sum # bx sum = 1
  }else if (ax_method == "last_smooth"){
    ax = Mx[,ncol(Mx)]
    ax[-1] <- stats::predict(stats::lm(Mx[-1,ncol(Mx)] ~ splines::ns(unique(data$age)[-1], df = round(length(unique(data$age))/5))))
    Mx <- Mx - ax
    svd_result <- svd(Mx)
    U <- svd_result$u # left singular vectors - age
    D <- svd_result$d # singular values
    V <- svd_result$v # right singular vectors - years

    bx <- U[,1]
    kt <- D[1] * V[,1]

    # Normalization
    bx.sum = sum(bx)
    kt <- kt * bx.sum
    kt <- kt - kt[length(kt)] # kt = 0 in the last year
    bx <- bx / bx.sum # bx sum = 1
  } else {
    stop("Choose `ax_method` arguement carefully")
  }

  if(ktadj == "Dmin"){

    if("Dx" %notin% colnames(data) | "N" %notin% colnames(data)){
      stop("for `ktadj = 'Dx'` adjustment in the data should be deaths (`Dx` column) and population (`N` column) by age")
    }

    Dx <- data %>% select(age, year, Dx) %>% pivot_wider(names_from = year, values_from = Dx) %>% select(-age) %>% as.matrix()
    Nx <- data %>% select(age, year, N) %>% pivot_wider(names_from = year, values_from = N) %>% select(-age) %>% as.matrix()

    fdmin <- function(k, ax, bx, Dx, Nx){
      sum(Dx) - sum(exp(ax + bx * k) * Nx)
    }
    kDx <- kt
    for(t in 1:ncol(Mx)){
      kDx[t] <- stats::uniroot(f = fdmin, interval = c(kt[t]-50, kt[t]+50), ax = ax, bx = bx, Dx = Dx[,t], Nx = Nx[,t], tol = 1e-6)$root[1]
    }
    kt <- kDx
  }else if (ktadj == "e0min"){

    e0 <- apply(exp(Mx + ax), 2, FUN = function(x) LT(age = unique(data$age), mx = x, ...)[1,"ex"])

    fe0 <- function(k, ax, bx, e0, ...){
      mx.hat <- exp(ax + bx * k)
      e0 - LT(age = unique(data$age), mx = mx.hat, ...)[1,"ex"]
    }
    kex <- kt
    for(t in 1:ncol(Mx)){
      kex[t] <- stats::uniroot(f = fe0, interval = c(kt[t]-50, kt[t]+50), ax = ax, bx = bx, e0 = e0[t], tol = 1e-6)$root[1]
    }
    kt <- kex
  } else if (ktadj == "poisson"){

    if("Dx" %notin% colnames(data) | "N" %notin% colnames(data)){
      stop("for `ktadj = 'poisson'` adjustment in the data should be deaths (`Dx` column) and population (`N` column) by age")
    }

    Dx <- data %>% select(age, year, Dx) %>% pivot_wider(names_from = year, values_from = Dx) %>% select(-age) %>% as.matrix()
    Nx <- data %>% select(age, year, N) %>% pivot_wider(names_from = year, values_from = N) %>% select(-age) %>% as.matrix()
    kpois <- kt
    for(t in 1:ncol(Mx)){
      kpois[t] <- stats::coef(stats::glm(round(Dx[,t]) ~ -1 + bx,
                                         offset = log(Nx[,t]) + ax,
                                         family = stats::poisson(link = "log")))[["bx"]]
    }
    kt <- kpois
  } else if (ktadj == "edaggermin"){

    edag <- apply(exp(Mx + ax), 2, FUN = function(x) edagger(age = unique(data$age), mx = x, ...)[1])

    # e-dagger is a U-shaped function of kt, so the target value is generally
    # attained twice. The adjustment is meant to be a small correction to the
    # SVD kt, so walk outwards from kt[t] in small steps and solve at the first
    # sign change found - i.e. at the root nearest to kt[t] - instead of
    # minimising the squared deviance over a wide interval, which lands on
    # whichever branch happens to be closer to the global minimum.
    kedag <- kt
    step <- 0.5
    maxbr <- 20
    for(t in 1:ncol(Mx)){
      fedag <- function(k) edag[t] - edagger(age = unique(data$age), mx = exp(ax + bx * k), ...)[1]
      lo <- hi <- kt[t]
      f.lo <- f.hi <- fedag(kt[t])
      root <- if(f.lo == 0) kt[t] else NA_real_
      while(is.na(root) && hi - kt[t] < maxbr){
        f.lo.new <- fedag(lo - step)
        if(f.lo.new * f.lo <= 0){
          root <- stats::uniroot(fedag, interval = c(lo - step, lo), tol = 1e-8)$root
          break
        }
        f.hi.new <- fedag(hi + step)
        if(f.hi.new * f.hi <= 0){
          root <- stats::uniroot(fedag, interval = c(hi, hi + step), tol = 1e-8)$root
          break
        }
        lo <- lo - step; f.lo <- f.lo.new
        hi <- hi + step; f.hi <- f.hi.new
      }
      if(is.na(root)){
        warning("`ktadj = 'edaggermin'`: observed edagger for period ", t,
                " is not attainable within kt +- ", maxbr, ", kt is left unadjusted")
        root <- kt[t]
      }
      kedag[t] <- root
    }
    kt <- kedag
  } else if (ktadj != "none"){
    stop("Choose `ktadj` arguement carefully")
  }

  ##### Fit
  mx.hat <- exp(ax + bx %o% kt)
  e0.hat <- apply(mx.hat, 2, FUN = function(x) LT(age = unique(data$age), mx = x, ...)[1,"ex"])

  ##### Forecast
  forecaster <- function(y = kt, mod = model){
    if(mod == "RWwD"){
      model <- forecast::Arima(y = y, order = c(0,1,0), include.drift = TRUE)
    }else if(mod == "ARIMA"){
      model <- forecast::auto.arima(y = y, seasonal = F)
    } else{
      stop("Choose `model` arguement carefully")
    }
    model
  }

  formodel <- forecaster()
  kt.for = forecast::forecast(formodel, bootstrap = boot, npaths = bn, h = n, level = 1-alpha) %>%
    as.data.frame()
  mx.for <- lapply(kt.for[,1], FUN = function(x) exp(ax + bx %o% x))
  mx.low <- lapply(kt.for[,3], FUN = function(x) exp(ax + bx %o% x))
  mx.high <- lapply(kt.for[,2], FUN = function(x) exp(ax + bx %o% x))

  e0.for <- sapply(mx.for, FUN = function(x) LT(age = unique(data$age), mx = x, ...)[1,"ex"])
  e0.low <- sapply(mx.low, FUN = function(x) LT(age = unique(data$age), mx = x, ...)[1,"ex"])
  e0.high <- sapply(mx.high, FUN = function(x) LT(age = unique(data$age), mx = x, ...)[1,"ex"])


  if(bx_method == "rotate"){

    # Ultimate age pattern of mortality decline, b_u(x): the mean of bx over
    # ages 15-64 for every age up to 64, and bx(x) * mean / bx(65) above it,
    # rescaled to sum to 1 (Li et al., 2013, Fig. 3).
    bx2 = bx
    bx.m = mean(bx2[unique(data$age) %in% 15:64])
    bxu = ifelse(unique(data$age) <=64, bx.m, NA)
    bxu[is.na(bxu)] <- bx2[which(is.na(bxu))] * bx.m /  bx2[which(is.na(bxu))][1]
    bxu = bxu / sum(bxu)

    # Rotation weight, Li et al. (2013, eq. 2). The linear weight runs from 0
    # at e0 = 80 to 1 at e0 = e0u = 102, hence the constant denominator; the
    # smooth weight raises it to the power p, with p = 0.5 as in the paper.
    e0u <- 102
    e0start <- 80
    p <- 0.5
    wsm <- function(e0v){
      w <- (e0v - e0start)/(e0u - e0start)
      (0.5 * (1 + sin(0.5*pi*(2*w - 1))))^p
    }
    # B(x,t), Li et al. (2013, eq. 3)
    Bx <- function(e0v){
      if(e0v < e0start){
        return(bx)
      }
      if(e0v >= e0u){
        return(bxu)
      }
      w <- wsm(e0v)
      (1 - w) * bx + w * bxu
    }
    # Li et al. (2013, eq. 4): life expectancy is projected with the standard
    # Lee-Carter model first, then K(t) is re-fitted so that the rotated age
    # pattern B(x,t) reproduces exactly that life expectancy. The rotation
    # therefore changes the age pattern of mortality, not the projected e0.
    # e0 is monotonically decreasing in K, so the root is unique.
    refitK <- function(e0target, bxi, k0){
      if(isTRUE(all.equal(bxi, bx))){
        return(k0)
      }
      g <- function(k) e0target - LT(age = unique(data$age), mx = exp(ax + bxi * k), ...)[1,"ex"]
      out <- tryCatch(
        stats::uniroot(g, interval = c(k0 - 20, k0 + 20), extendInt = "yes", tol = 1e-8)$root,
        error = function(e) NA_real_
      )
      if(is.na(out)){
        warning("`bx_method = 'rotate'`: K(t) could not be re-fitted for one period, ",
                "kt is used as is and life expectancy is not preserved there")
        out <- k0
      }
      out
    }

    rotate1 <- function(e0target, k0){
      bxi <- Bx(e0target)
      exp(ax + bxi %o% refitK(e0target, bxi, k0))
    }

    for(t in seq_along(kt)){
      mx.hat[,t] <- rotate1(e0.hat[t], kt[t])
    }
    for(t in seq_len(n)){
      mx.for[[t]]  <- rotate1(e0.for[t],  kt.for[t,1])
      mx.low[[t]]  <- rotate1(e0.low[t],  kt.for[t,3])
      mx.high[[t]] <- rotate1(e0.high[t], kt.for[t,2])
    }
    # e0.hat / e0.for / e0.low / e0.high are preserved by construction and are
    # deliberately not recomputed here.
  }

  ##### Merging
  kt.findat <- data.frame(year = unique(data$year), kt = kt, conf.low = NA, conf.high = NA) %>%
    rbind(x = ., y = data.frame(year = (max(data$year) + 1):(max(data$year) + n),
                                kt = kt.for[,1],
                                conf.low = kt.for[,2],
                                conf.high = kt.for[,3])
    )

  e0.obs <- apply(exp(Mx + ax), 2, FUN = function(x) LT(age = unique(data$age), mx = x, ...)[1,"ex"])
  e0.findat <- data.frame(year = unique(data$year), e0.obs = e0.obs, e0.hat = e0.hat, conf.low = NA, conf.high = NA) %>%
    rbind(x = ., y = data.frame(year = (max(data$year) + 1):(max(data$year) + n),
                                e0.obs = NA,
                                e0.hat = e0.for,
                                conf.low = e0.low,
                                conf.high = e0.high)
    )


  mx.findat <- data.frame(year = lapply((max(data$year) + 1):(max(data$year) + n), FUN = function(x) rep(x, length(unique(data$age)))) %>% unlist(),
                          age = rep(unique(data$age), n),
                          mx.obs = NA,
                          mx.hat = unlist(mx.for),
                          conf.low = unlist(mx.high),
                          conf.high = unlist(mx.low)
  )

  mx.hat <- mx.hat %>% as.data.frame()
  colnames(mx.hat) = unique(data$year)
  mx.hat <- mx.hat %>%
    mutate(age = unique(data$age)) %>%
    pivot_longer(cols = !age,
                 names_to = "year",
                 values_to = "mx.hat"
    ) %>%
    arrange(year, age)
  mx.findat <- left_join(mx.hat %>% mutate(year = as.numeric(year)),
                         data %>% select(year, age, mx.obs = mx), by = c("year", "age")
  ) %>%
    mutate(conf.low = NA,
           conf.high = NA) %>%
    select(everything(colnames(mx.findat))) %>%
    rbind(x = ., y = mx.findat) %>%
    as.data.frame()


  return(
    list(
      model = formodel,
      kt = kt.findat %>% mutate(conf.low = ifelse(year == max(data$year), kt, conf.low), conf.high = ifelse(year == max(data$year), kt, conf.high)),
      ex0 = e0.findat %>% mutate(conf.low = ifelse(year == max(data$year), e0.hat, conf.low), conf.high = ifelse(year == max(data$year), e0.hat, conf.high)),
      mx = mx.findat %>% mutate(conf.low = ifelse(year == max(data$year), mx.hat, conf.low), conf.high = ifelse(year == max(data$year), mx.hat, conf.high))
    )
  )
}

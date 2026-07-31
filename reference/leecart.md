# Lee-Carter model

Lee-Carter model

## Usage

``` r
leecart(
  data,
  n = 10,
  alpha = 0.05,
  model = "RWwD",
  ax_method = "classic",
  bx_method = "classic",
  boot = FALSE,
  bn = 1000,
  ktadj = "none",
  ...
)
```

## Arguments

- data:

  Dataframe in the long format with the following columns: `age`,
  `year`, `mx` (age specific mortality rates). For some types of `ktadj`
  argument `N` (population at age x) and `Dx` (number of deaths at
  age x) columns should also be presented.

- n:

  Numeric. Forecasted horizon

- alpha:

  Numeric. The level of uncertainty. By default, `alpha = 0.05` for 95%
  CI.

- model:

  Character. Model type for kt forecasting. Can be "RWwD" for random
  walk with drift (by default, for original Lee-Carter model) or "ARIMA"
  for ARIMA model which parameters are chosen automatically by
  [`forecast::auto.arima()`](https://pkg.robjhyndman.com/forecast/reference/auto.arima.html).

- ax_method:

  Character. Method for ax calculation. Can be "classic" from original
  Lee-Carter model (by default), "last" or "last_smooth". See details.

- bx_method:

  Character. Method for bx calculation. Can be "classic" from original
  Lee-Carter model (by default) and "rotate" for rotating bx (Li et al.,
  2013).

- boot:

  Logical. Should bootstrap estimates for uncertainty be used? `FALSE`
  by default.

- bn:

  Numeric. Used if `boot = TRUE`, number of bootstrap samples. By
  default, `bn = 1000`.

- ktadj:

  Character. Type of `kt` adjustment. It can be set to 'none' (defaukt,
  no adjustment), 'Dmin', 'e0min', 'poisson' or 'edaggermin' (see
  Details). Note that 'Dmin' and 'poisson' require data on the
  age-specific number of deaths (`Dx` column in the data) and the
  age-specific population (`N` column in the data).

- ...:

  Optional. Additional arguments for
  [`LT()`](https://vadvu.github.io/demor/reference/LT.md) function.

## Value

A list with four components: `model`, the fitted time-series model used
to forecast `kt`; `kt`, a data frame with historical and forecast
mortality index values and confidence intervals; `ex0`, a data frame
with observed, fitted, and forecast life expectancy at birth and
confidence intervals; and `mx`, a data frame with observed, fitted, and
forecast age-specific mortality rates and confidence intervals.

## Details

The **`model`** argument specifies the forecasting method.

- `model ="RWwD"` – classic random walk option

- `model = "ARIMA"` for selecting a more complex time series model

The **`ax_method`** argument allows to control how `a_x` is calculated.

- `ax_method = "classic"` – classic option with the average of the
  logarithm of mortality rates (but there is so-called "jump-off bias").

- `ax_method = "last"` uses the logarithm of mortality for the last
  available year (as proposed in Lee & Miller, 2001).

- `ax_method = "last_smooth"` uses data for the last year with smoothing
  (see Ševčíková et al., 2016, p. 288).

The **`bx_method`** argument allows to control how `b_x` is calculated.

- `bx_method = "classic"` for the original method.

- `bx_method = "rotate"` for the rotational variant (see Li et al.,
  2013).

With `bx_method = "rotate"`, `b_x` is rotated towards an ultimate age
pattern \\b_u(x)\\ once life expectancy passes 80 years, the rotation
being complete at \\e_0^u = 102\\ years: \$\$w(t) = \frac{e_0(t) -
80}{e_0^u - 80}, \\ \\ \\ w_s(t) = \left\\ 0.5 \left\[ 1 + \sin\left(
\frac{\pi}{2}(2w(t) - 1) \right) \right\] \right\\^{p}\$\$ \$\$B(x,t) =
\begin{cases} b_x, & e_0(t) \< 80 \\ (1 - w_s(t))b_x + w_s(t)b_u(x), &
80 \le e_0(t) \< e_0^u \\ b_u(x), & e_0^u \le e_0(t) \end{cases}\$\$
with \\p = 0.5\\ as in Li et al. (2013). Following that paper, life
expectancy is first projected with the standard Lee-Carter model, and
\\K(t)\\ is then re-fitted so that \\\log\[m(x,t)\] = a_x + B(x,t)K(t)\\
reproduces exactly that life expectancy. The rotation therefore changes
the projected age pattern of mortality, not the projected \\e_0\\: the
`ex0` component of the output is identical for `"classic"` and
`"rotate"`, and the difference shows up only in `mx`. Note that Li et
al. (2013) trigger the rotation with two-sex combined life expectancy,
while `leecart()` models one population at a time and therefore uses its
own \\e_0\\. The `kt` component of the output remains the Lee-Carter
\\k_t\\ that the time series model was fitted to, not the re-fitted
\\K(t)\\.

The **`ktadj`** argument allows to control how `k_t` is calculated.

- `ktadj = "none"` for no adjustment.

- `ktadj = "Dmin"` for minimizing the deviance of predicted/actual
  annual deaths (as proposed in the original Lee-Carter paper). This
  method requires data on the age-specific number of deaths (`Dx` column
  in the data) and the age-specific population (`N` column in the data).

- `ktadj = "e0min"` for minimizing the deviance of predicted/actual life
  expectancy (as proposed in Lee & Miller, 2001).

- `ktadj = "poisson"` for minimizing the deviance from a Poisson model,
  where the dependent variable is the age-specific annual number of
  deaths (as proposed in Booth et al., 2002). This method requires data
  on the age-specific number of deaths (`Dx` column in the data) and the
  age-specific population (`N` column in the data).

- `ktadj = "edaggermin"` for minimizing the deviance of predicted/actual
  e-dagger (see
  [`edagger()`](https://vadvu.github.io/demor/reference/edagger.md)) as
  proposed in Rabbi & Mazzuco, 2021.

## References

Booth, H., Maindonald, J., & Smith, L. (2002). Applying Lee-Carter under
conditions of variable mortality decline. Population Studies, 56(3),
325-336.
[doi:10.1080/00324720215935](https://doi.org/10.1080/00324720215935)

Lee, R. D., & Carter, L. R. (1992). Modeling and forecasting US
mortality. Journal of the American Statistical Association, 87(419),
659–671.
[doi:10.1080/01621459.1992.10475265](https://doi.org/10.1080/01621459.1992.10475265)

Lee, R., & Miller, T. (2001). Evaluating the performance of the
Lee-Carter method for forecasting mortality. Demography, 38(4), 537–549.
[doi:10.1353/dem.2001.0036](https://doi.org/10.1353/dem.2001.0036)

Li, N., Lee, R., & Gerland, P. (2013). Extending the Lee-Carter Method
to Model the Rotation of Age Patterns of Mortality Decline for Long-Term
Projections. Demography, 50(6), 2037–2051.
[doi:10.1007/s13524-013-0232-2](https://doi.org/10.1007/s13524-013-0232-2)

Rabbi, A. M. F., & Mazzuco, S. (2021). Mortality forecasting with the
Lee-Carter method: Adjusting for smoothing and lifespan disparity.
European Journal of Population, 37(1), 97-120.
[doi:10.1007/s10680-020-09559-9](https://doi.org/10.1007/s10680-020-09559-9)

Ševčíková, H., Li, N., Kantorová, V., Gerland, P., & Raftery, A. E.
(2016). Age-Specific Mortality and Fertility Rates for Probabilistic
Population Projections. In R. Schoen (Ed.), Dynamic Demographic Analysis
(Vol. 39, pp. 285–310). Springer International Publishing.
[doi:10.1007/978-3-319-26603-9_15](https://doi.org/10.1007/978-3-319-26603-9_15)

## Examples

``` r
age <- 0:20
year <- 2000:2009
lc_data <- expand.grid(age = age, year = year)
lc_data$mx <- exp(-7 + 0.09 * lc_data$age - 0.02 * (lc_data$year - min(year)))
fit <- leecart(lc_data, n = 2)
head(fit$kt)
#>     year    kt conf.low conf.high
#> x.1 2000  1.89       NA        NA
#> x.2 2001  1.47       NA        NA
#> x.3 2002  1.05       NA        NA
#> x.4 2003  0.63       NA        NA
#> x.5 2004  0.21       NA        NA
#> x.6 2005 -0.21       NA        NA
```

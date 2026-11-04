# Changelog

## demor 1.0.13

1.  New function
    [`fertcast()`](https://vadvu.github.io/demor/reference/fertcast.md)
    – extrapolation method of Myrskylä, Goldstein & Cheng (2013) with
    simulated prediction intervals. In the comparison of 20 methods by
    Bohk-Ewald, Li & Myrskylä (2018) this method had the highest overall
    forecast accuracy.

## demor 1.0.12

1.  [`LT()`](https://vadvu.github.io/demor/reference/LT.md): correction
    of `Lx` calculation (there was an error when `ax` was not equal to
    half the interval).
2.  [`asdt()`](https://vadvu.github.io/demor/reference/asdt.md):
    correction of `L_not_i` calculation. `l_not_i` starts from `l0` so
    that it shares the radix with `lx`.
3.  [`leslie()`](https://vadvu.github.io/demor/reference/leslie.md),
    [`ccm()`](https://vadvu.github.io/demor/reference/ccm.md) and
    [`plot_pyr()`](https://vadvu.github.io/demor/reference/plot_pyr.md):
    unequal age intervals (e.g. `c(0, 1, 5, 10, ...)`) are now unified
    correctly.
4.  [`leecart()`](https://vadvu.github.io/demor/reference/leecart.md):
    - `ktadj = "poisson"` corrected (there was a problem with offset
      selection through `stats`).
    - `ktadj = "edaggermin"` minimized the squared deviance over a wide
      interval, and since e-dagger is a U-shaped function of `kt` it
      could converge on the wrong branch. It now solves for the root
      nearest to the unadjusted `kt` and warns when no root exists.
    - zero `mx` values are now interpolated log-linearly over age within
      each year.
    - `bx_method = "rotate"` now follows Li et al. (2013): the rotation
      weight uses the constant denominator of their eq. (2), and `K(t)`
      is re-fitted as in their eq. (4). The rotation therefore changes
      the projected age pattern of mortality decline, not the projected
      `e0`, so `ex0` is now identical for `"classic"` and `"rotate"` and
      the difference shows up only in `mx`.
5.  [`decomp()`](https://vadvu.github.io/demor/reference/decomp.md):
    `method = "pollard"` is corrected.
6.  [`yll()`](https://vadvu.github.io/demor/reference/yll.md): a
    user-supplied `standard` no longer produces `NA` with `age.int = 5`.
7.  [`edagger()`](https://vadvu.github.io/demor/reference/edagger.md):
    correction for the value for the open-ended age group.

## demor 1.0.11

1.  [`fert.approx()`](https://vadvu.github.io/demor/reference/fert.approx.md):
    - now returns an object of class `fert.approx`
    - added
      [`predict.fert.approx()`](https://vadvu.github.io/demor/reference/predict.fert.approx.md),
      so fitted fertility schedules can be predicted on new ages with
      `predict(fit, age = 15:49)`
    - Added asymptotic uncertainty estimates for
      [`fert.approx()`](https://vadvu.github.io/demor/reference/fert.approx.md)
      via `se.method = "asymptotic"`, which is now the default when
      `se = TRUE`. Bootstrap uncertainty estimates remain available with
      `se.method = "bootstrap"`.
2.  [`yll()`](https://vadvu.github.io/demor/reference/yll.md) and
    [`mort.approx()`](https://vadvu.github.io/demor/reference/mort.approx.md)
    now use [`match.arg()`](https://rdrr.io/r/base/match.arg.html) for
    the `type` and `model` arguments, so defaults work when the argument
    is omitted.
3.  [`edagger()`](https://vadvu.github.io/demor/reference/edagger.md):
    corrected the contribution of the open (last) age interval, which
    previously made `e-dagger` scale with the life-table radix `l0` (it
    biased overall estimate unfortunately). Results are now
    radix-invariant.
4.  [`leslie()`](https://vadvu.github.io/demor/reference/leslie.md):
    correction to the documentation: before defaults were stated
    incorrectly.

## demor 1.0.10

CRAN release: 2026-05-22

- First CRAN release.

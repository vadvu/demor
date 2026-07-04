# Changelog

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

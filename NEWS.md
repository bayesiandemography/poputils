
# poputils (development version)

## New features

- New generic functions `refine_fit()` and `is_refined()`, for
  refining the approximation to the posterior of a fitted model, and
  testing whether a model has been refined. poputils supplies no
  methods; they come from modelling packages, such as popcounts.
- New functions for developers to integrate numerically over one
  outer parameter of a model fitted with TMB: `.tmb_grid()` profiles
  the Laplace-approximated marginal on an adaptive grid and stores
  the Gaussian of the other parameters at each grid point,
  `.draws_tmb_grid()` makes draws, and `.tmb_grid_check()` checks
  the linear approximation used for the inner parameters.
- New generic function `sim_study()`, for simulation studies of a
  model: generating data sets from one model, fitting another (by
  default the same one), and comparing estimates with the values
  used to generate the data. poputils supplies no methods. As with
  `replicate_data()`, the generic is shared by modelling packages,
  such as bage and popcounts.
- New functions for developers to correct a Gaussian approximation to
  a posterior by importance sampling: `.psis()` (Pareto-smoothed
  importance weights, with the diagnostic k-hat, following
  `loo::psis()`), `.resample_systematic()`, `.rmvt()` and `.dmvt()`
  (multivariate t), and, for models fitted with TMB,
  `.tmb_outer_is()` and `.draws_outer_is()`, which resample the outer
  parameters using the Laplace-approximated marginal and draw the
  inner parameters from their conditional distribution. `.fit_tmb()`
  now also returns the precision matrix.
- New functions for developers `.logit_normal_mean()` and
  `.logit_normal_solve_mu()`, which calculate the mean of a
  logit-normal distribution, and the location parameter that gives
  a required mean. The calculations are done in a C++ header,
  `poputils/logit_normal.hpp`, which packages with compiled code,
  including TMB templates, can use via `LinkingTo: poputils`.
- New generic functions `is_fitted()` and `unfit()`, for testing
  whether a model has been fitted and resetting it to its unfitted
  state. poputils supplies no methods. As with `replicate_data()`,
  the generics are shared by modelling packages, such as bage and
  popcounts, so that they can be loaded together without one
  masking the other's functions.
- New functions for developers, for fitting models with TMB and
  drawing from a multivariate normal approximation to the
  posterior. They are designed to be used together, but each can
  be used on its own.
  - `.make_seeds()` and `.with_seed()` create seeds and evaluate
    code with a seed, restoring R's random number state exactly
    afterwards.
  - `.optimize()` minimises a function with `nlminb()`, `optim()`
    with method `"BFGS"` or `"CG"`, or `nlminb()` followed, if it
    does not converge, by `"BFGS"`.
  - `.chol_prec()` calculates a sparse Cholesky factorisation of a
    precision matrix, adding a small quantity to the diagonal if
    needed; `.rmvnorm_prec_chol()` draws from a multivariate normal
    given the factorisation; and `.draws_free_fixed()` draws values
    for all parameters of a model, some of which are held fixed.
  - `.fit_tmb()` fits a model created by `TMB::MakeADFun()`, and
    returns point estimates and a factorised precision matrix, from
    which draws can be made at any time. `.tmb_est_prec()` and
    `.tmb_is_free()` do parts of the job. TMB is suggested, not
    imported.
  poputils now imports the Matrix package.
- New generic function `replicate_data()`, for creating replicate
  datasets from a model, typically as a way of checking the model.
  poputils supplies no methods. The generic is shared by modelling
  packages, such as bage and popcounts, so that they can be loaded
  together without one masking the other's `replicate_data()`.
- New functions for developers, `.stable_composition_one_sex()` and
  `.stable_composition_two_sex()`, calculate the age composition, or
  age-sex composition, of a stable population, from `Lx`, the
  representative age of each age group, and the growth rate (for
  instance from `.intrinsic_growth_rate()`). The two-sex version
  splits births using a sex ratio, and returns a list with elements
  `female` and `male`. Both work with rvecs. They, and
  `.intrinsic_growth_rate()`, use a header-only C++ file,
  `poputils/stable.hpp`, which other packages can use, including in
  TMB templates, through `LinkingTo: poputils`. In the header, the
  growth rate is found with a fixed number of Newton steps, so that
  automatic differentiation can record the calculation once.
- New functions for developers, `.mx_to_lifetab_const()`,
  `.lx_to_mx_const()`, `.brass_logit_lx()`, and
  `.e0_to_alpha_brass()`, calculate life tables assuming a constant
  hazard within each age interval, and, for Brass logit models, the
  level that gives a target life expectancy. They
  work on matrices (one column per life table, for instance per
  draw), check inputs only minimally, and are much faster than
  `lifetab()`. The calculations are in a header-only C++ file,
  `poputils/lifetab_const.hpp`, which other packages can use,
  including in TMB templates, through `LinkingTo: poputils`.
- New dataset `booth_standard_single`, a version of the Booth
  fertility standard for single years of age, from Table 3 of Booth
  (1984). Summed to five-year age groups, it reproduces
  `booth_standard`.
- New families of functions for checking numeric values:
  `count_diagnose()` and `count_assert()` for counts,
  `prob_diagnose()` and `prob_assert()` for probabilities, and
  `rate_diagnose()` and `rate_assert()` for rates. The `diagnose`
  functions report on each condition, in the same format as the
  diagnose functions in package **agetime**, and the `assert`
  functions raise an error if any condition fails, and otherwise
  return their input invisibly. Some conditions are always checked
  (for instance, counts must be finite and non-negative), and others
  are optional (`no_na`, `no_zero`, `no_one`, `whole`). Messages give
  an example of each failure, including its position. All functions
  accept rvecs, and have `x_arg` and `call` arguments for use inside
  other functions. By default, errors name the function itself; a
  calling function can supply `call = rlang::current_env()` so that
  errors name that function instead.
- New functions `sex_is_missing()` and `sex_is_total()` identify
  labels for sex not stated (`NA`, `"Missing"`, `"Not stated"`,
  `"Unknown"`, ...) and for totals over sexes (`"Total"`,
  `"Both sexes"`, `"Persons"`, ...). Unlike `reformat_sex()`, they
  do not raise errors for labels they do not recognise, so they can
  be used to separate out such labels before calling
  `reformat_sex()`.
- New function `find_var_popn()` identifies a population variable,
  recognising `popn`, `pop`, `population`, `count`, `value`,
  `person`, their plurals, and `n`.
- `find_var_age()`, `find_var_sexgender()`, `find_var_time()`, and
  `find_var_popn()` have a new argument `error`. When `error` is
  `TRUE` and no variable, or more than one, is recognised, they raise
  an informative error (listing the variables and the recognised
  names) instead of returning `NULL`. A `call` argument lets calling
  functions name themselves in the error. The default, `error =
  FALSE`, keeps the previous behaviour.
  The errors have classes `"poputils_error_find_var_none"` (no
  variable recognised) and `"poputils_error_find_var_multiple"` (more
  than one), both also with class `"poputils_error_find_var"`, so a
  calling function can, for instance, accept a missing optional
  variable but not two candidates.
- New functions `collapse_dims()` and `collapse_levels()` aggregate
  data frames. `collapse_dims()` removes whole dimensions, such as
  region or sex. `collapse_levels()` merges levels within dimensions,
  such as regions or age groups, using a named list, a lookup table,
  or a function such as `combine_age()`. Counts are summed. Rates,
  probabilities, means, and ratios are combined using a weight `wt`:
  weighted means over dimensions where the weight is partitioned, and
  sums over dimensions where the weight is shared, such as cause of
  death or destination of migrants (`wt_shared`). All measures can be
  rvecs.
- New function `lifetab_decrement()` calculates multiple-decrement
  life tables, such as life tables by cause of death. Inputs are
  decrement-specific rates or probabilities, and there can be several
  decrement dimensions, such as cause and place of death. The result
  gives `qx`, `lx`, `dx`, and `Lx` for each decrement cell, and these
  sum across cells to the ordinary life table. All inputs can be
  rvecs.
- New function `delete_decrements()` calculates decrement-deleted
  (cause-deleted) life tables from a multiple-decrement life table
  created by `lifetab_decrement()`. Each decrement cell is deleted in
  turn, and the result is an ordinary life table, including life
  expectancy, for each deleted cell. Results are exact under the
  `"constant"` and `"linear"` methods, which are detected
  automatically, and use the formula from Preston et al. (2001)
  otherwise.
- New functions `decompose_ex()` and `decompose_ex_decrement()`
  decompose differences in life expectancy into contributions by age
  group, and, for multiple-decrement life tables, by decrement, such
  as cause of death. Life tables are compared along a variable such
  as time or sex, against a base value. Methods are `"Arriaga"` and
  `"Horiuchi"`, and there is no default. Contributions can be rvecs,
  and can be summarized with `collapse_dims()`.

## Bug fixes

- `lifetab()` and `lifeexp()` with the `"constant"` method no longer
  return `NaN` when a closed age group has a mortality rate of `Inf`
  or a probability of dying of 1. Everyone in that age group now dies
  at the start of the interval, so `Lx` is 0, and life expectancy at
  earlier ages is calculated as usual. `q0_to_m0()` with
  `infant = "constant"` now returns `Inf`, rather than `NaN`, when
  `q0` is 1.
- `lifetab()` and `lifeexp()` with the `"constant"` method are now
  accurate for very small mortality rates and probabilities of dying,
  such as probabilities below about 1e-11.
- `lifetab()` now removes existing life table columns so that every
  life table quantity in the result comes from the current
  calculation. With no `suffix`, existing `mx`, `qx`, `lx`, `dx`,
  `Lx`, and `ex` columns are removed, and an existing `ax` column is
  removed unless `ax` was supplied. A column that is the mortality
  input, or a `by` or grouping variable, is kept. With a `suffix`,
  only the suffixed columns are replaced, and the original `mx` and
  `qx` columns stay. `lifeexp()` continues to replace only `ex`.
  `lifetab()`, `lifeexp()`, and `tfr()` also read columns after those
  removals, so later columns are no longer taken from the wrong place.
- `reformat_age()` now labels numeric life table ages from their own
  lower limits when the series has a gap. For example, in
  `c(0, 1, 5, ..., 50, 60)`, 60 is labelled `"60+"` rather than
  `"55-59"`.
- `tfr_to_asfr_scale()` now scales every standard rate by the same
  factor, `tfr / sum(value * width)`. It gives an error when the
  standard includes an open age group.
- `check_age(unique = TRUE)` now treats different spellings of the
  same age group as duplicates. For example, `"0"` and `"infant"`
  are reported as the same age group. The message names both
  spellings. `lifetab()` and `tfr()` use this check.
- `lifeexp()` with `child = "CD"` now uses the age-0 mortality rate
  in the Coale-Demeny formula for ages 1-4. Previously, calculating
  life expectancy from age 1 used the 1-4 rate in place of the infant
  rate. The result now matches the `"1-4"` row of `lifetab()`. If
  age 0 is absent and `ax` is not supplied for `"1-4"`, `lifeexp()`
  gives an error.
- `lifeexp()`, `age_labels()`, and `set_age_open()` now require whole
  numbers for ages. For example, `lifeexp(at = 60.7)` and
  `age_labels(min = 0.9)` give an error instead of silently using
  `60` and `0`. `60` and `60.0` are still accepted.
- `lifetab()` and `lifeexp()` now give an error when a `qx`
  calculation has only one age group. The open age group is
  calculated from the previous age group, so `qx` needs at least
  two. This includes `lifeexp()` at an age that leaves only the
  final age group. A supplied `ax` does not bypass the error.
- `tfr()` now names the `by` group where a problem occurred.
  Previously the message always named the last group.
- `tfr()` now ignores unused levels of a `sex` factor. A level that
  does not appear in the data is no longer checked.
- `check_n()` now uses the supplied name in the message when a value
  is not divisible by `divisible_by`. For example, with
  `nm_n = "count"`, the message names `count` rather than `nm_n`.
- `rr3()` now gives an error when the rounded value would fall
  outside the range of an R integer. Previously,
  `.Machine$integer.max` rounded up, and `-.Machine$integer.max`
  rounded down, wrapped around to a value of the opposite sign.
- `reformat_sex()` now accepts `"woman"`, `"girl"`, `"man"`, and
  `"boy"`. `find_label_female()` recognizes `"woman"`, and
  `find_label_male()` recognizes `"man"`. `"girls"` and `"boys"`
  match only those words.
- `reformat_age()` now prefers one-year ages, then five-year ages,
  then life table ages, when labels fit more than one type. This is
  the same order as `age_group_type()`. For example, `c("0", "90+")`
  is filled with one-year ages. A series that includes `"1-4"` or
  `"5-9"` is still treated as a life table.


## Documentation

- The vignette now gives the correct constant-mortality formula for
  `a0` when the input is `q0`.
- The vignette now gives the Coale-Demeny formula for females aged
  1-4, with a `q0` input, as `1.524 - 1.625 q0`.
- The vignette now uses `q0`, rather than `m0`, in the Coale-Demeny
  threshold for female `a0` when the input is `q0`.
- The vignette now places age-interval widths as left subscripts on
  the life table symbols, so that they render correctly.
- The help for `lifetab()` now defines `qx` as the probability of
  dying.


# poputils 0.6.1

## Reducing minimum R version

- Reduced minimum R version required from 4.3.0 to 4.2.0, following
  the reduction in package `rvec`.


## Bug fix

- Discovered that function `ex_to_lifetab_brass()` was using a
  non-standard formula (applying logit to lx rather than 1 -
  lx). Hard-deprecated the function, and created a new function,
  `e0_to_lifetab_logit()`, that uses the correct formula.


# poputils 0.6.0

## Interface

- Extended `.intrinsic_growth_rate()` to allow for rvec `mx` and `Lx`
  arguments.
- Improved documentation for `tfr_to_asfr_scale()` and
  `ex_to_lifetab_brass()`.
  

# poputils 0.5.0

## Interface

* Renamed `iran_fertility` to `irn_fert`.
* Renamed `nzmort` to `nzl_mort`.
* Renamed `nzmort_rvec` to `nzl_mort_rvec`.
* Added function `.intrinsic_growth_rate()` to calculate growth rate
  associated with fertility, mortality schedules. Fairly low level -
  more user-friendly functions calling `intrinsic_growth_rate()` will
  be added in due course.
* `ex_to_lifetable_brass()` returns a tibble rather than a base R data
  frame.
* `asfr` argument for `tfr()` now defaults to `asfr`.

## Internal calculations

* `to_matrix()` now uses `rlang::all_of()` with tidyselect arguments,
  to avoid deprecation warnings.


# poputils 0.4.2

## Interface

* Modify function `rr3` to use C code. (#30)
* Modified tests for upcoming changes to package `rvec` (where random
  variant functions for discrete distributions will always return
  doubles).

# poputils 0.4.1

* Modify C++ function `qx_to_ex()` to avoid possible memory leekage
  found by valgrind.
  

# poputils 0.4.0

## Interface

* If `data` already contains columns called `"lx"`, `"Lx"`, `"dx"`,
  `"ex"`, then `lifetab()` overwrites these columns, with a message,
  rather than creating new versions.
* `at` argument to `lifeexp()` can now be a vector with length
  > 1. In this case, `lifeexp()` calculates life expectancy for each
  value (within each combination of the 'by' variables, if present.)
* Added `n_core` argument to `lifetab()` and `lifeexp()`. Setting
  `n_core` to a value greater than 1 triggers parallel processing.
* Added `closed` argument to `check_age()`, to check whether the
  oldest age group is closed.
* Added function `tfr()` for calculating total fertility rates.
* Extended vignette.


## Bug fixes

* `combine_age()` previously not working properly if `"to"` is
  `"five"`, and lower limit of youngest age group in `x` not divisible
  by 5.
* `ex_to_lifetab_brass()` previously assumed, without checking that
  age groups were correctly ordered. `ex_to_lifetab_brass()` now
  automatically reorders them.


# poputils 0.3.3

## Bug fixes

* Previously calling `lifetab()` with value supplied for `qx` created
  a duplicate `qx` column in the result. The extra column has been
  removed.
  

## Interface

* Added `at` argument to `lifeexp()`.
* Removed `mx` column from output of `lifetab()` when calculated from
  mx (to be consistent with behaviour of `lifetab()` when calculated
  from qx.)


## New functions

* Added function `check_n()`.
* Added function `q0_to_m0()`.
* Added function `rr3()`.
* Added function `trim_01()`.


## Internal

* Removed `stop(gettextf(` style error messages, except in functions
  involving age (which will be superceded by package **agetime**.


# poputils 0.3.2

## Internal 

* Removed all uses of `rvec::rvec.is.numeric()`, in preparation for
  removing from **rvec** package.
  
## Bug fixes

* Fixed bug in `combine_age()`. Previously giving wrong answers when
  last age group was closed.

# poputils 0.3.1

## Bug fixes

* Fixed "lifetab.cpp:455:16: runtime error: inf is outside the
  range of representable values of type 'int'" - changed nx from int
  to double

# poputils 0.3.0

* Released on to CRAN

# poputils 0.2.0

* Coverage of tests 100 percent


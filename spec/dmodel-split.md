# Splitting model-fitting machinery into its own package, dmodel (2026-11-27)

Status: agreed (answers at the end). Done 2026-11-27: steps 2 (dmodel holds the group, as a fresh copy), 3 (popcounts uses dmodel) and 4 (poputils 0.7.0.9010 without the group; popcounts and dac require it).

## 1. Why

poputils has been losing its coherence (user, 2026-11-27). Its description ("tasks commonly encountered when preparing and analysing demographic data") fits most of it, but the 0.7.0 development versions added a second, unrelated body of code: machinery for fitting Bayesian models with TMB and drawing from them, and the generic interface for fitted models. This group:

- is about computation, not demography;
- roughly doubles poputils' scope, and brings Matrix and TMB-specific code;
- will grow when bage is refactored to use it (user: "I suspect that this package might grow over time when we start to refactor 'bage'");
- **is not on CRAN** (every function in it is new since poputils 0.6.1), so moving it now breaks nothing for CRAN users; after poputils 0.8.0 it would need deprecations.

So it moves to a new package, **dmodel** (name: user, 2026-11-27; Q1), experimental like dac. poputils keeps the demography.

## 2. What moves

Everything below is new in the 0.7.0 development versions. No code that stays in poputils calls any of it (checked 2026-11-27; `e0_to_lifetab.R` uses `stats::optimize()`, not poputils' `.optimize()`).

| Area | Exported | Files |
|---|---|---|
| TMB fitting | `.fit_tmb()`, `.tmb_est_prec()`, `.tmb_is_free()` | R/tmb.R |
| Optimisation | `.optimize()` | R/optimize.R |
| Grid over outer parameters | `.tmb_grid()`, `.draws_tmb_grid()`, `.tmb_grid_check()` | R/tmb_grid.R |
| Importance sampling | `.tmb_outer_is()`, `.draws_outer_is()`, `.psis()`, `.resample_systematic()`, `.rmvt()`, `.dmvt()` | R/tmb.R, R/importance.R |
| Multivariate normal, by precision | `.chol_prec()`, `.rmvnorm_prec_chol()`, `.draws_free_fixed()` | R/mvnorm_prec.R |
| Logit-normal | `.logit_normal_mean()`, `.logit_normal_solve_mu()` | R/logit_normal.R, src/logit_normal.cpp, inst/include/poputils/logit_normal.hpp |
| Seeds | `.make_seeds()`, `.with_seed()` | R/seed.R |
| Generics for fitted models | `is_fitted()`, `unfit()`, `refine_fit()`, `is_refined()`, `replicate_data()`, `sim_study()` | R/fitted.R, R/replicate_data.R, R/sim_study.R |

With them: their internal helpers, tests, the developer section of poputils' package help page that lists them, and NEWS entries.

**Dependencies.** dmodel imports Matrix (used only by this group: poputils drops it), cli, rlang, and rvec if any of the code returns rvecs; LinkingTo cpp11; Suggests TMB, sparseMVN, loo (tests). dmodel does not depend on poputils.

## 3. What stays in poputils

Life tables, fertility, stable populations, decomposition; age and sex labels; `find_var_*()`; `collapse_dims()`, `collapse_levels()`; `count_/prob_/rate_diagnose()` and `_assert()`; `rr3()`; datasets; and the small programming helpers already on CRAN (`check_n()`, `to_matrix()`, `logit()`, ...; whether to trim these: dac spec/messages.md, Q4). C++: life tables, constant-hazard life tables, `rr3()`, stable populations, `logit()`; headers `lifetab_const.hpp`, `stable.hpp`.

## 4. Who changes

- **popcounts:** calls to `poputils::.fit_tmb()` and the rest become `dmodel::`; its methods for the generics register on dmodel's; DESCRIPTION imports dmodel, and `LinkingTo` adds dmodel for `logit_normal.hpp` (keeping poputils for the other headers it uses). Files: R/fit.R, R/draws.R, R/refine.R, R/obs.R, R/replicate_data.R, and its TMB template.
- **bage:** nothing now (it doesn't use the group yet); later, its refactor uses dmodel.
- **poputils:** the group removed; dev version bumped (0.7.0.9010). No deprecation needed, since none of it reached CRAN.

## 5. Order

1. Settle the uncommitted work in poputils (R/collapse.R, 2026-11-27).
2. Create dmodel (repository, skeleton with dac's conventions: `dev` branch, spec/, CLAUDE.md), and copy the group in as a fresh start (Q5), with tests passing and R CMD check clean.
3. popcounts switches to dmodel (tests passing).
4. poputils drops the group (0.7.0.9010); popcounts and dac require it.

Each step leaves every package working, since poputils keeps the group until popcounts no longer uses it.

## Questions

- **Q1. Name.** `dmod` (user's suggestion): check that it is free on CRAN and not confusing next to existing packages. Title, e.g. "Fitting and Drawing from Bayesian Models"?
- **Q2. Scope statement** for dmodel's DESCRIPTION and help page: "machinery for fitting Bayesian models with TMB, and drawing from them, plus generic functions for fitted models", or narrower (TMB only) or broader (any model-fitting infrastructure shared by bayesiandemography packages)?
- **Q3. Logit-normal.** A statistical utility rather than fitting machinery, but used only by models (popcounts' TMB template). Move with the group (proposed), or stay in poputils beside `logit()`?
- **Q4. Seeds.** `.make_seeds()` and `.with_seed()` are used for reproducible draws: move (proposed), or stay as general utilities?
- **Q5. History.** Copy the files into dmodel as a fresh start (proposed: simple), or carry their git history across (`git filter-repo`)?
- **Q6. Later CRAN.** When bage uses dmodel, dmodel must reach CRAN before bage's release. Note now, decide then.

### Answers (user, 2026-11-27)

- **Q1.** `dmodel`: `dMod` is already on CRAN (checked 2026-11-27: no `dmodel`).
- **Q2.** Engine only, for now: fitting, posterior draws and their refinements, and generic functions for fitted models; components (priors, likelihoods) may join when bage is refactored, and popcounts' design should bear that in mind. **Demographic modelling only:** "the 'd' is for 'demographic'. I think we should avoid any temptation to try to create tools for modelling in general - let's focus only on the narrower domain of demographic modelling." Draft wording (from option (c), without components):
  - Title: "Tools for Bayesian Demographic Models"
  - Description: "Fit Bayesian demographic models, draw from their posterior distributions, and work with fitted models through common generic functions, such as simulation studies and replicate data. Machinery shared by packages for demographic modelling, such as bage and popcounts. Experimental."
- **Q3.** Logit-normal moves with the group.
- **Q4.** Seeds move with the group.
- **Q5.** Fresh copy, without the git history.
- **Q6.** Noted: dmodel reaches CRAN before a bage release that uses it.

## Related: programming exports (2026-11-27)

The six programming exports already on CRAN (`check_n()`, `check_equal_length()`, `check_no_overlap_colnums()`, `groups_colnums()`, `matrix_to_list_of_cols()`, `matrix_to_list_of_rows()`) are deprecated in poputils 0.8.0 and removed in the release after (user, 2026-11-27; dac spec/messages.md, Q4). Packages carry their own copies, as standalone files from bdtools. poputils then exports only demographic tools. Done in dev 2026-11-27: the exports are wrappers that call `lifecycle::deprecate_warn()` (R/deprecated.R), and poputils itself uses internal versions, `<name>_impl()`. popcounts replaced its use of `check_n()`; bage changes at its next release.

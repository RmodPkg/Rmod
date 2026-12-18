---
name: rmod
description: Help with the Rmod R package for solving dynamic (economic) models in discrete time. Use when writing or editing Rmod model files (.Rmod), compiling/running models (compileRmod, calib, dynsolve), defining shocks, calibration targets, pre-processor macros (@CESd, @CESf, @IF, @FOR), distribution functions, numerical integration (integrate), importing Dynare .mod files, fixing Rmod compile errors, or asking about Rmod user-facing functions.
---

# Rmod

Rmod is an R package for solving dynamic deterministic models in discrete time
(primarily economics). A plain-text `.Rmod` file defines model primitives such
as first-order conditions and resource constraints; Rmod compiles it to
efficient R and/or C++ code that solves transition paths between steady states.
Models can also be written to disk as standalone R scripts or R/C++ packages.

## Typical workflow

```r
compileRmod("~/models/rbc.Rmod")   # compile + load + run the run block
```

A model file with a `run` block does everything in one call. The minimal
example (`rbc_nolab.Rmod`, also in `examples/`):

```
model:
    Cons:      Cons[tt+1]/Cons[tt] = betta*(1 + alpha*K[tt+1]^(alpha-1) - delta)
    K|predet:  K[tt+1] = (1-delta)*K[tt] + K[tt]^alpha - Cons[tt]

calib:
   betta = 0.99
   alpha = 1.0/3.0
   delta = 0.025

run:
   calib()         # calibrate model
   K[1] = K0*0.95  # some shock
   dynsolve()      # solve transition path between steady states
```

Lifecycle: `compileRmod()` -> `calib()` fills all variables with calibration
values (initial steady state) -> enter one or several shocks -> `dynsolve()`
computes the final steady state (`tt = tend`) and the transition. Changing a
parameter or shock does **not** require recompiling; adding an equation does.

Key `compileRmod()` arguments (full list: `rd/compileRmod.Rd`):
`run = FALSE` (load only), `run = "no_load"` (only return the Rmodobj),
`write = TRUE` (write R scripts), `write = TRUE, cpp = TRUE` (R/C++ package,
auto-installed; `noinstall = TRUE` to skip installation), `envir = ...`
(target environment), `cpp = TRUE` (C++ code). Assign the result to capture
the `Rmodobj`: `mymodel = compileRmod(...)`; reload later with
`loadRmodobj(mymodel)`. Reset a loaded model via `calib()` (variables only)
or `loadRmodobj(mymodel)` (everything).

## Grammar essentials

Full grammar: `manual/grammar.Rmd`.
Blocks in detail: `manual/blocks_details.Rmd`.
Multi-dimensional variables (loop controls, reduce functions, worked example): `manual/multidim_details.Rmd`.

- File = blocks declared by a keyword + colon; order irrelevant, blocks may
  repeat. Keywords: `model` (required), `calib`, `startguess`, `func`,
  `preproc`, `dim`, `option`, `run`, `prerun`. Statements end like R
  expressions; comments start with `#`.
- **model block**: one equation per endogenous variable, declared as
  `Name: equation` with optional attributes before the colon and loop
  controls / pre-proc sugar after: `K|predet: K[j, tt+1] = ... | j = 1:5`.
  Attributes: `predet`, `bounds[min, max]`, `slack = varname`.
  Omitted loop controls default to the full dimension from the `dim` block.
- **Reduce functions** (`model`, `calib`, `startguess`): `sum_i()`, `prod_i()`,
  `mean_i()` (body first, then indices) and `count_i()` (indices only), e.g.
  `S: S[j, tt] = sum_i(X[j, k, tt], k)` or `sum_i(X[k, tt], k = 1:2)`. Expanded
  at compile time; aggregated indices are excluded from default loop controls.
  Details: `manual/multidim_details.Rmd`.
- **calib block**: parameters and exogenous variables (time-varying
  parameters). Declaration types: direct `delta = 0.025` (or evaluatable
  `alpha = 1/3`), const `delta | const = 0.025` (literal value baked in at
  compile time), promised `delta` (value set later, e.g. in run block),
  explicit `delta: delta = 0.2*Y0/K0`, implicit target `psi: L0 = 0.7`
  (calibrates `psi` such that `L0 = 0.7`).
- **Time**: `tt` is the time index (not `t`), `tend` the last period; default
  `tt = 1:300` (change in `dim` block). Variables are matrices/arrays with
  the time dimension last; parameters are scalars/arrays without time.
- **Names**: `[A-Za-z][A-Za-z0-9_]*`, must not clash with R keywords/functions
  and must **not end with `0`**. Calibration values of time-varying
  variables get a trailing `0`: exogenous variable `X` is declared in `calib`
  as `X0 = 10` and referenced in model equations as `X[tt]`.
- **Intermediate terms** (`model` and `calib` blocks): `eos := 1/rho`,
  auto-inserted (parenthesized) into all equations of that block, can nest
  and can contain indices: `Y[tt] := Y(X1[tt], X2[tt], X3[tt])`.
- **if/else**: inside statements only (conditional expressions), evaluated at
  run time: `x1[tt] = if (sigC == 1) log(Cons[tt]) else ...`. Both branches
  stay in the model unless the parameter is `const`. Compile-time `@IF` /
  `@ELSEIF` / `@ELSE` / `@ENDIF` macros instead activate/deactivate whole
  model parts (conditions evaluated at compile time, define values in a
  `prerun` block or the calling environment).
- **func block**: `name = function(args) body` and partials
  `name = partial(f, arg)`. Parameters are globally accessible (no need to
  pass them); time-varying inputs must be arguments; all args/params scalar.
  Functions used directly in the `model` block must be whitelisted in
  `Rmod_allowed_funcs` (see `rd/Rmod_allowed_funcs.Rd`).
- **Distribution functions** (`model`, `calib`, `func`): built-in PDFs and
  CDFs `dnorm`/`pnorm`, `dlnorm`/`plnorm`, `dunif`/`punif`, `dexp`/`pexp`,
  `dgamma`/`pgamma`, `dbeta`/`pbeta`, and `dgenbeta`/`pgenbeta` (generalized
  Beta on `[min, max]`, see `rd/genbeta.Rd`). Only the quantile and key
  distribution parameters are supported (no `lower.tail`, `log`, `log.p`, or
  `scale`). Derivatives exist w.r.t. all supported arguments *except* the shape
  parameters of `pgamma()`, `pbeta()`, and `pgenbeta()` (which therefore must
  not depend on model variables or calibrated parameters). C++ compilation
  using gamma/beta distributions (or `gamma()`) requires the `BH` package.
  Details: `manual/blocks_details.Rmd`.
- **Numerical integration** (`model`, `calib`, `func`):
  `integrate(f, lower, upper, ...)`, where `f` is a user-defined function from
  the `func` block integrated over its first argument. `lower` and `upper` may
  be numbers (including `-Inf`/`Inf`), parameters, or model expressions; extra
  arguments to `f` follow `upper` (by position or name), while `calib`
  parameters remain accessible inside `f`. Works with `partial()` and both
  symbolic (`Deriv`) and automatic (`AD`) differentiation via Leibniz's rule.
  `integrate` is a reserved name. C++ compilation requires the `BH` package.
  Details: `manual/blocks_details.Rmd`.
- **Pre-proc sugar**: aliasing and loops in one line via pipe-separated
  replacements: `U@x@s = U@x(Cons@s, L@s) | @s = 0, [tt], [tt+1] | @x = , _C, _L`.
  Macro functions `@CESd`/`@CESd_calib` (func/calib) and `@CESf`/`@CESf_calib`
  generate CES boiler-plate; `@FOR` loops; `@INCLUDE("file.Rmod")` inlines
  another file. Details + all macro arguments: `manual/preproc_details.Rmd`;
  check expansions with `macrofunc_parse()`.

## Rmod file style

- Use a comment header for `Rmod` files. Do not blindly copy file headers from example files.
For a new file add: name of the file, description of the model, current date, name of the current user, note about being created using the `rmod` skill.
When editing an existing file: update description of the model if necessary, add "last edited" time stamp to date.

## Function reference

Look up arguments/details in the named `rd/` file.

| Task | Functions | Reference |
|---|---|---|
| Compile / load / write models | `compileRmod()`, `preprocRmod()` | `rd/compileRmod.Rd`, `rd/preprocRmod.Rd` |
| Rmod objects | `loadRmodobj()`, `runRmodobj()`, `writeRmodobj()`; methods `print()`, `summary()`, `plot()`, `as.list()` | `rd/Rmodobj.Rd` |
| Solve | `calib()`, `ss()`, `dynsolve()` | `rd/calib.Rd`, `rd/ss.Rd`, `rd/dynsolve.Rd` |
| Shocks (AR(1), stochastic) | `shock_add()`, `shock_unknown()`, `shock_imp()`, `shock_stoch()`, `var_stoch()` | `rd/shocks.Rd` |
| Stochastic/extended path | `extendpath()`, `stochsim()` | `rd/extendpath.Rd`, `rd/stochsim.Rd` |
| Filter | `hpfilter()`, `hpfilter0()` | `rd/hpfilter.Rd`, `rd/hpfilter0.Rd` |
| Check macro expansion | `macrofunc_parse()` | `rd/macrofunc_parse.Rd` |
| Dynare import / export | `importmod()`, `mod2Rmod()`, `exportRmod()`, `exportRmodobj()`, `Rmod2mod()` | `rd/importmod.Rd`, `rd/mod2Rmod.Rd`, `rd/exportRmod.Rd`, `rd/exportRmodobj.Rd`, `rd/Rmod2mod.Rd` |
| Performance (C++) | `precompile()`, `clear_cache()` | `rd/precompile.Rd`, `rd/clear_cache.Rd` |
| Utilities | `zeros()`, `partial()`, `packs()`, `unpacks()`, `thisfile()`, `dgenbeta()`, `pgenbeta()` | `rd/zeros.Rd`, `rd/partial.Rd`, `rd/packs.Rd`, `rd/unpacks.Rd`, `rd/thisfile.Rd`, `rd/genbeta.Rd` |

Solver basics: `calib()` solves the calibration system (supports inverted
calibration targets, auto-partitioned into sequential blocks); `ss(tt = ...)`
computes the steady state using exogenous variables at `tt` (usually
`ss(tt = 1)` initial or `ss(tt = tend)` final); `dynsolve(starttime = ...)`
computes the transition (`starttime` = period when agents learn the news);
`extendpath()`/`stochsim()` for stochastic simulations. Solver options
`verbose`, `maxiter`, `tol`, etc. in the `rd/` files.

## Where to find details (packaged docs)

Keyword index: find the topic, open the file.

**Language and blocks**

| Topic / keywords | File |
|---|---|
| Grammar, statements, names, indices | `manual/grammar.Rmd` |
| Supported model types & variable types (endogenous, exogenous, parameters) | `manual/variables.Rmd` |
| Blocks in detail: model (incl. distributions & `integrate()`), calib, startguess, func, preproc, dim, option, run, prerun | `manual/blocks_details.Rmd`, `articles/web_blocks.Rmd` |
| Short list of block keywords | `manual/blocks_short.Rmd`, `rd/Rmod-blocks.Rd` |
| Multi-dimensional variables: `dim` block, loop controls, reduce functions, indexed macros/calibration, multi-sector example | `manual/multidim_details.Rmd`, `articles/web_multidim.Rmd` |
| Pre-processor: intermediate terms, aliasing, CES macros, @IF/@FOR, @INCLUDE | `manual/preproc_details.Rmd`, `articles/web_preproc.Rmd`, `rd/Rmod-preprocessor.Rd` |
| Run-time conditionals: if/else in equations, swapping exo/endo, conditioning on tt | `manual/runtime_cond_details.Rmd`, `articles/web_runtime_cond.Rmd` |
| Everything in one page (grammar + blocks + example + objects + output + reset) | `rd/Rmod-package.Rd`, `manual/Rmod_package.Rmd` |

**Running and objects**

| Topic / keywords | File |
|---|---|
| Simple model + how to run | `manual/simpleRmod.Rmd`, `articles/web_get_started.Rmd` |
| Rmod objects: load, run, write, print/summary/plot | `manual/Rmodobj.Rmd` |
| Where model output goes: envir, Rmodfunc/Rmodctrl/Rmoddata | `manual/output.Rmd` |
| Resetting a model | `manual/reset.Rmd` |

**Methods and background**

| Topic / keywords | File |
|---|---|
| Unanticipated shocks, news shocks, `starttime` | `articles/web_unanticipated.Rmd` |
| Occasionally binding constraints | `articles/web_bounds.Rmd` |
| Calibration system partitioning (CSPA), inverted targets | `articles/web_calib_part.Rmd` |
| Performance: compile vs run time, C++ | `articles/web_speed.Rmd` |
| How Rmod works internally (incl. distributions & `integrate()`, only if really needed) | `articles/web_underhood.Rmd` |

**Practical**

| Topic / keywords | File |
|---|---|
| Importing Dynare models | `articles/web_importmod.Rmd` |
| FAQ: what Rmod does/doesn't, Dynare comparison, C++ trade-offs | `articles/web_faq.Rmd` |
| Troubleshooting installation | `articles/web_troubleshoot.Rmd` |
| Refactoring generated code | `articles/web_refactoring.Rmd` |
| Installation, RStudio addins, editor syntax support | `articles/README.Rmd`, `articles/web_sugar.Rmd`, `rd/rs_addins.Rd` |

## Example models (examples/)

| File | Demonstrates |
|---|---|
| `rbc_nolab.Rmod` | Minimal 2-equation RBC, the canonical template |
| `rbc.Rmod` | Endogenous labor, func + preproc + run blocks, CRRA utility with if/else |
| `rbc_given_psi.Rmod` | RBC with labor, `psi` set directly (no calibration target) |
| `rbc_habit.Rmod` | Habit formation, log utility, no labor |
| `rbc_shocks.Rmod` | RBC with labor; shock lists built with `shock_add()`, `shock_unknown()`, `shock_imp()`, `shock_stoch()` and solved with `extendpath()` |
| `rbc_ssj.Rmod` | Equations written directly without user functions; two shock paths incl. news shock |
| `rbc_pp_def_if.Rmod` | Runtime if/else inside a user function (nested CES/CD production) |
| `Hansen1985_lab.Rmod` / `Hansen1985_ind_lab.Rmod` | Hansen (1985) divisible/indivisible labor; `stochsim()` with `var_stoch()` |
| `blanchard_closed.Rmod` / `blanchard_open.Rmod` | Blanchard-Yaari OLG, closed / small open economy |
| `blanchard_arm_gov.Rmod` | Blanchard-Yaari OLG, Armington assumption with `@CESd` demand splits and government |
| `ak_life_cycle.Rmod` | 80-age Auerbach-Kotlikoff OLG life-cycle household problem (exogenous income, interest rate, survival probabilities); demonstrates age-indexed equations (`a-1`, `a+1`), boundary conditions, and promised vector parameters (`y0[a]`, `gam0[a]`) set in `run` |
| `DMP_simple.Rmod` | Diamond-Mortensen-Pissarides search model |
| `Pissarides2000_ch2_ch6.Rmod` | Dynamic Pissarides (2000) ch. 2 & 6 search model (endogenous job destruction & acceptance); demonstrates `dlnorm()`/`plnorm()` and `integrate()` for conditional expectations |
| `energy_production.Rmod` | Deeply nested CES/Cobb-Douglas production with energy inputs using macro functions |
| `Marsh_demand_2goods.Rmod` / `Hicks_demand_2goods.Rmod` | Static (10 cases) Marshallian / Hicksian input demands with a 2-input `@CESf` production function |
| `k_inv_multidim.Rmod` / `k_inv_multidim_v2.Rmod` | Multi-dimensional variables (`dim` block, indices `j`, `k`); `v2` omits explicit loop controls where full `dim` ranges apply |
| `k_inv_multidim_reduce.Rmod` | Reduce functions `sum_i()`, `prod_i()`, `mean_i()`, `count_i()` on multi-dimensional variables |
| `blanchard_multisector.Rmod` | Multi-sector Blanchard-Yaari small open economy with input-output structure: loop controls, reduce functions, indexed `@CESd`/`@CESf`/`@CDf` macros (`ind`, `ind_aggr`) and their `_calib` versions, promised calibration of a matrix (`aQi[i,j]`) set in `run` |
| `portfolio_problem_v1.Rmod` / `portfolio_problem_v2.Rmod` / `portfolio_problem_v3.Rmod` / `portfolio_problem_v4.Rmod` | Portfolio problem with quadratic holding/adjustment costs and bounds on holdings, demonstrates using `bounds` |
| `time_varying_budget.Rmod` | Budget rule conditioning on `tt`, regime switching at run time |

## Model-writing checklist

1. Start from the closest file in `examples/` (see table above).
2. Set `dim` if the horizon or cross-sectional indices differ from default.
3. One equation per endogenous variable; mark predetermined ones `|predet`.
4. Declare every parameter and every exogenous variable (`X0 = ...`) in `calib`.
5. `calib()`, then check the initial steady state (`ss(tt = 1)`), then add shocks, then `dynsolve()`.
6. Inspect results (see "Reading results").

## Reading results

After `dynsolve()` variables live in the target environment (`envir`) as
matrices, time in the last dimension: `K[1:tend]`, `K0` is the period-0
(initial steady state) value. Use `plot(0:tend, c(K0, K))`, or
`summary()`, `plot()`, `as.list()` on the `Rmodobj` (`manual/Rmodobj.Rmd`,
`manual/output.Rmd`). Use `hpfilter()` for detrending.

## Debugging solver failures

- Run `calib()` and `ss()` first; if they fail, the problem is in the model
  or calibration, not in the transition.
- Use `verbose = TRUE`, raise `maxiter`, and provide a `startguess` block
  (`manual/blocks_details.Rmd`) for hard steady states.
- Increase `tend` if the path has not converged to the final steady state.
- Test with small shocks first; then scale up.
- Compile errors: see the "Fix a Rmod compile error" recipe.

## Rmod files: location and paths

Keep `.Rmod` files in the user's model folder (e.g. `~/models/`), not in the
package. For paths relative to the current file (e.g. `@INCLUDE`) use
`thisfile()`.

## Do not

- Do not recompile to change a parameter or shock; only new/changed equations need it.
- Do not edit generated R/C++ code by hand (change the `.Rmod` file instead).
- Do not use `t` as time index (`tt`) and do not end names with `0`.

## Common pitfalls

- Time index must be the last dimension; cross-sectional indices are
  lowercase only: `X[i, j, tt]`.
- if/else must be inside a statement; an R-style `if () { }` block spanning
  statements is not valid.
- `@IF` conditions are evaluated at compile time and cannot reference model
  variables/parameters - define them in a `prerun` block or the calling
  environment.
- Make sure `tend` is large enough that shocks fade out and the model
  converges to the final steady state.
- Rmod compile errors carry a type (`input`, `preproc`, `syntax`, `grammar`,
  `logic`) that points to the failing block/stage.
- For `@CESd`/`@CESf` pairs, options must be used consistently in the `func`
  and `calib` calls.
- Distribution functions only accept the quantile and key parameters (no
  `log`, `lower.tail`, `log.p`, or `scale`), and shape parameters of
  `pgamma()`, `pbeta()`, and `pgenbeta()` cannot depend on model variables or
  calibrated parameters (no derivative rules).
- The first argument of `integrate()` must be a user function defined in the
  `func` block (not an inline expression or built-in function directly).
  Compiling models with `integrate()`, `gamma()`, or gamma/beta distributions
  to C++ (`cpp = TRUE`) requires the `BH` package.

## Task recipes

- **Add endogenous labor supply**: copy the pattern from `examples/rbc.Rmod`:
  extend utility with `- psi*L^(1+sigL)/(1+sigL)`, take partials, add FOC
  `L: -U_L[tt]/U_C[tt] = Y_L[tt]`, add target `psi: L0 = 0.7`.
- **Use distributions / partial expectations (`integrate`)**: define the
  integrand (e.g. `fxe = function(x) x * dlnorm(x, mu, sig)`) in `func` and
  call `integrate(fxe, R[tt], Inf)` in `model` or `calib`; see
  `examples/Pissarides2000_ch2_ch6.Rmod` and `manual/blocks_details.Rmd`.
- **Fix a Rmod compile error**: read the error type and position; check the
  statement against the grammar rules above / `manual/grammar.Rmd`; most
  common causes: missing `name:` declaration, invalid names (trailing `0`,
  R keywords), missing `X0` declaration for an exogenous variable,
  pre-proc aliasing issues (`manual/preproc_details.Rmd`).
- **Shock a variable** (quick guide: assignment in `run` = simple; shock
  lists = several/AR(1)/stochastic, see `examples/rbc_shocks.Rmod`; `starttime` = news): simple: assign in the run block, e.g. `K[1] = K0*0.95`
  (unanticipated, period 1), `TFP[] = TFP[] + 0.05` (all periods), or
  `Z[30:tend] = 2` (anticipated); AR(1)/stochastic: `shock_add()`,
  `shock_imp()`, `shock_stoch()`, `shock_unknown()` + `extendpath()`/`stochsim()`
  (see `rd/shocks.Rd`); unanticipated with news: `dynsolve(starttime = t)`
  (see `articles/web_unanticipated.Rmd`).
- **Write a model from tex FOCs**: derive FOCs and resource constraints first;
  one `Name: lhs = rhs` line each; utility and production in `func` with
  `partial()` derivatives; calibrate with targets.
- **Plot in the run block**: `plot(0:tend, c(K0, K))` (variables are matrices
  with `tend` columns; prepend the calibration value `K0` for period 0); see
  `examples/rbc_nolab.Rmod` and `examples/rbc_ssj.Rmod`.
- **Import a Dynare .mod file**: `importmod(infile)` converts basic
  declarations and the model block; batch via `mod2Rmod(indir, outdir)`;
  always expect manual cleanup afterwards (see `rd/importmod.Rd`).

## Updating this skill

`rd/`, `manual/`, `articles/` and `examples/` are mirrored from the Rmod repo
(`man/`, `inst/manual/`, `vignettes/articles/`, `README.Rmd`, `inst/examples/`)
with `rsync --delete` by `make skill` (also run by `make`, `make readme`,
`make full`). Do not edit them by hand. New sources must be referenced in this
file manually.

Install: copy the `rmod` folder to `.agents/skills` (OpenCode, Copilot),
`.claude/skills/` (Claude Code) or `.cursor/skills/` (Cursor), in the project
directory (local) or home directory (global).

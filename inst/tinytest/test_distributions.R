# Test: Distribution functions (derivative rules, argument checks, dual numbers in R, C++ versions incl. AutoDiff)

source("helper.R", local = TRUE)

# Unit tests -----------------------------------

sigs = Rmod:::Rmod_distr_sigs

# argument values for each distribution function (within the support)
test_args = list(
  dnorm    = list(x = 0.3, mean = 0.1, sd = 0.7),
  pnorm    = list(q = 0.3, mean = 0.1, sd = 0.7),
  dlnorm   = list(x = 1.3, meanlog = 0.1, sdlog = 0.6),
  plnorm   = list(q = 1.3, meanlog = 0.1, sdlog = 0.6),
  dunif    = list(x = 0.3, min = -0.2, max = 1.5),
  punif    = list(q = 0.3, min = -0.2, max = 1.5),
  dexp     = list(x = 0.8, rate = 1.7),
  pexp     = list(q = 0.8, rate = 1.7),
  dgamma   = list(x = 1.4, shape = 2.3, rate = 1.6),
  pgamma   = list(q = 1.4, shape = 2.3, rate = 1.6),
  dbeta    = list(x = 0.35, shape1 = 2.3, shape2 = 3.1),
  pbeta    = list(q = 0.35, shape1 = 2.3, shape2 = 3.1),
  dgenbeta = list(x = 0.8, shape1 = 2.3, shape2 = 3.1, min = -0.5, max = 2.5),
  pgenbeta = list(q = 0.8, shape1 = 2.3, shape2 = 3.1, min = -0.5, max = 2.5)
)

expect_identical(names(test_args), names(sigs))

noderiv_args = list(pgamma = "shape", pbeta = c("shape1", "shape2"), pgenbeta = c("shape1", "shape2"))
expect_identical(names(noderiv_args), Rmod:::Rmod_distr_noderiv)

rfun = function(fname) get(fname, envir = asNamespace("Rmod"))

# symbolic derivative (Deriv) w.r.t. all supported arguments (NA if not available)
deriv_symb = function(fname, vals) {
  ex  = as.call(c(as.name(fname), lapply(names(vals), as.name)))
  env = list2env(vals, parent = asNamespace("Rmod"))
  vapply(names(vals), function(nm) {
    if (nm %in% noderiv_args[[fname]]) return(NA_real_)
    eval(Deriv::Deriv(ex, nm, cache.exp = FALSE), env)
  }, numeric(1))
}

# derivative rules (via Deriv) vs. central finite differences
for (fname in names(test_args)) {
  vals = test_args[[fname]]
  symb = deriv_symb(fname, vals)
  for (nm in names(vals)) {
    if (nm %in% noderiv_args[[fname]]) next
    h = 1e-6
    v1 = vals; v1[[nm]] = v1[[nm]] + h
    v0 = vals; v0[[nm]] = v0[[nm]] - h
    fd = (do.call(rfun(fname), v1) - do.call(rfun(fname), v0)) / (2 * h)
    expect_equal(unname(symb[nm]), fd, tolerance = 1e-7, info = paste(fname, "w.r.t.", nm))
  }
}

# Deriv substitutes formal argument names in derivative rules (log -> FALSE for d-functions), logb() is used instead
expect_false(grepl("FALSE", Rmod:::deparse0(Deriv::Deriv(quote(dlnorm(x, m, s)), "x"))))
expect_false(grepl("FALSE", Rmod:::deparse0(Deriv::Deriv(quote(dgamma(x, k, r)), "k"))))

# pexp: derivative w.r.t. rate is positive
expect_true(eval(Deriv::Deriv(quote(pexp(0.8, r)), "r"), list(r = 1.7)) > 0)

# arguments without derivative rule: user-facing error (evaluated and unevaluated stop() of the derivative rule)
expect_error(utils::capture.output(Rmod:::Derivstr("pgamma(x, y, 2)", "y", cache.exp = FALSE, env = globalenv())), class = "logic_error")
expect_error(utils::capture.output(Rmod:::Derivstr("pbeta(x, y^2, 2)", "y", cache.exp = FALSE, env = globalenv())), class = "logic_error")
expect_error(utils::capture.output(Rmod:::Derivstr("pgenbeta(x, 2, y)", "y", cache.exp = FALSE, env = globalenv())), class = "logic_error")
expect_identical(Rmod:::Derivstr("pgamma(x, y, 2)", "x", cache.exp = FALSE, env = globalenv())[["derivat"]], "dgamma(x, y, 2)")

# C++ translation: positional arguments with default values, C++ names only for function calls
expect_identical(Rmod:::R2Cpp_expr("pgamma(K[tt], rate = r, shape = 2) + gamma(3)"), "Rmod::pgamma(K(tt), 2.0, r) + Rmod::gamma(3.0)")
expect_identical(Rmod:::R2Cpp_expr("dnorm(x) + pnorm(x, sd = s)"), "Rmod::dnorm(x, 0.0, 1.0) + Rmod::pnorm(x, 0.0, s)")
expect_identical(Rmod:::R2Cpp_expr("dgenbeta(x, 2, 3, max = 4)"), "Rmod::dgenbeta(x, 2.0, 3.0, 0.0, 4.0)")
expect_identical(Rmod:::R2Cpp_expr("digamma(a) * logb(b) + is.finite(b)"), "Rmod::digamma(a) * std::log(b) + std::isfinite(b)")
expect_identical(Rmod:::R2Cpp_expr("dnorm_x + mydnorm(x) + x.dnorm(x)"), "dnorm_x + mydnorm(x) + x_dnorm(x)")

# C++ resources only if required
expect_identical(Rmod:::distr_cpp_head("y = x + 1;")[["head"]], character(0))
expect_false(Rmod:::distr_cpp_head("y = Rmod::pnorm(x, 0.0, 1.0);")[["boost"]])
expect_true(Rmod:::distr_cpp_head("y = Rmod::pnorm(x, 0.0, 1.0);")[["head"]][1] == "#include \"distributions.h\"")
if (requireNamespace("BH", quietly = TRUE)) expect_true(Rmod:::distr_cpp_head("y = Rmod::digamma(x);")[["boost"]])

# dual numbers (automatic differentiation in R)
if (requireNamespace("dual", quietly = TRUE)) {

  env_dual = new.env()
  eval(parse(text = Rmod:::gen_dual_lift_code(names(sigs))), envir = env_dual) # generated code as in funcs.R / Rmodobj2mem()

  for (fname in names(test_args)) {
    vals  = test_args[[fname]]
    n     = length(vals)
    duals = lapply(seq_len(n), function(i) dual::dual(vals[[i]], replace(numeric(n), i, 1)))
    names(duals) = names(vals)
    has_rule = !(names(vals) %in% noderiv_args[[fname]])
    duals[!has_rule] = vals[!has_rule] # arguments without derivative rule as numeric values

    r_pos   = do.call(env_dual[[fname]], unname(duals))
    r_named = do.call(env_dual[[fname]], rev(duals))
    expect_equal(r_pos@f, do.call(rfun(fname), vals), info = fname)
    expect_equal(r_pos@grad[has_rule], unname(deriv_symb(fname, vals))[has_rule], info = fname)
    expect_equal(r_named@grad, r_pos@grad, info = fname)
  }

  # fall back to the original function for numeric arguments (incl. unsupported arguments)
  expect_identical(env_dual$pnorm(0.5, lower.tail = FALSE), pnorm(0.5, lower.tail = FALSE))
  expect_identical(env_dual$dgenbeta(0.5, 2, 3), dgenbeta(0.5, 2, 3))

  # argument without derivative rule
  expect_error(env_dual$pgamma(1.4, dual::dual(2.3, 1), 1.6), pattern = "Rmod_noderiv")

  # lifted functions preserve original formals so Deriv::Deriv() is unaffected when lifted functions shadow stats in .GlobalEnv
  for (fname in names(test_args)) {
    expect_identical(formals(env_dual[[fname]]), formals(rfun(fname)), info = paste("formals:", fname))
  }
  had_plnorm = exists("plnorm", envir = globalenv(), inherits = FALSE)
  if (had_plnorm) old_plnorm = get("plnorm", envir = globalenv(), inherits = FALSE)
  assign("plnorm", env_dual$plnorm, envir = globalenv())
  on.exit({
    if (had_plnorm) assign("plnorm", old_plnorm, envir = globalenv()) else if (exists("plnorm", envir = globalenv(), inherits = FALSE)) rm("plnorm", envir = globalenv())
  }, add = TRUE)
  expect_identical(Rmod:::Derivstr("plnorm(x, mu, sig)", "x", cache.exp = FALSE, env = globalenv())[["derivat"]], "dlnorm(x, mu, sig)")
  if (had_plnorm) assign("plnorm", old_plnorm, envir = globalenv()) else rm("plnorm", envir = globalenv())
}

# cache key reacts to changes in Deriv::drule
dr1 = list2env(as.list(Deriv::drule), parent = emptyenv())
dr2 = list2env(as.list(Deriv::drule), parent = emptyenv())
dr1[["tmp_cache_fn"]] = alist(x = 2 * x)
dr2[["tmp_cache_fn"]] = alist(x = 3 * x^2)
expect_false(identical(Rmod:::hash_drule(dr1), Rmod:::hash_drule(dr2)))

# Model tests ----------------------------------

if (!at_home() && Sys.getenv("R_COVR") != "true") exit_file("Skipping long-running tests on CRAN!")

# separate directory (on-the-fly C++ compilation clears all files in tempdir())
path_distr = paste0(path_tmp, "_distr")
dir.create(path_distr, showWarnings = FALSE)

write_rmod = function(txt, name) {
  rmod_file = file.path(path_distr, paste0(name, ".Rmod"))
  writeLines(txt, rmod_file)
  return(rmod_file)
}

rmod_base = function(extra_model = NULL, extra_func = NULL, extra_calib = NULL, extra_guess = NULL) c(
  "model:",
  "  Cons: Cons[tt+1]/Cons[tt] = betta*(1 + alpha*K[tt+1]^(alpha-1) - delta)",
  "  K|predet: K[tt+1] = (1-delta)*K[tt] + K[tt]^alpha - Cons[tt]",
  extra_model,
  if (!is.null(extra_func)) c("func:", extra_func),
  "calib:",
  "  betta = 0.99",
  "  alpha = 1.0/3.0",
  "  delta = 0.025",
  extra_calib,
  "startguess:",
  "  K = 29",
  "  Cons = 2.3",
  extra_guess
)

compile_quiet = function(rmod_file, ...) utils::capture.output(compileRmod(rmod_file, run = "no_load", use_cache = FALSE, verbose = FALSE, ...))

# only supported arguments
expect_error(compile_quiet(write_rmod(rmod_base("  v: v[tt] = pnorm(K[tt], 30, 5, lower.tail = FALSE)"), "distr_err_1")), class = "grammar_error")
expect_error(compile_quiet(write_rmod(rmod_base("  v: v[tt] = dgamma(K[tt], 2, scale = 3)"), "distr_err_2")), class = "grammar_error")
expect_error(compile_quiet(write_rmod(rmod_base("  v: v[tt] = pgamma(K[tt])"), "distr_err_3")), class = "grammar_error")
expect_error(compile_quiet(write_rmod(rmod_base("  v: v[tt] = G(K[tt])", "  G = function(K) plnorm(K, 1, 2, FALSE)"), "distr_err_4")), class = "grammar_error")
expect_error(compile_quiet(write_rmod(rmod_base(extra_calib = "  a = dnorm(0.2, log = TRUE)"), "distr_err_5")), class = "grammar_error")

# derivative w.r.t. arguments without derivative rule (model variables, via user functions, calibrated parameters)
for (dtype in c("Deriv", "AD")) {
  expect_error(compile_quiet(write_rmod(rmod_base("  v: v[tt] = pgamma(Cons[tt], K[tt], 2)"), "distr_nd_1"), deriv_type = dtype, deriv_type_calib = dtype), class = "logic_error")
  expect_error(compile_quiet(write_rmod(rmod_base("  v: v[tt] = pbeta(0.3, 2, Cons[tt])"), "distr_nd_2"), deriv_type = dtype, deriv_type_calib = dtype), class = "logic_error")
  expect_error(compile_quiet(write_rmod(rmod_base("  v: v[tt] = G(K[tt])", "  G = function(K) pgenbeta(0.5, K, 2)"), "distr_nd_3"), deriv_type = dtype, deriv_type_calib = dtype), class = "logic_error")
  expect_error(compile_quiet(write_rmod(rmod_base("  v: v[tt] = pbeta(0.3, s, 2) + K[tt]", extra_calib = "  s: v0 = 30"), "distr_nd_4"), deriv_type = dtype, deriv_type_calib = dtype), class = "logic_error")
  expect_silent(compile_quiet(write_rmod(rmod_base("  v: v[tt] = pgamma(Cons[tt], s, 2) + pbeta(Cons[tt]/K[tt], s, 2)", extra_calib = "  s = 2"), "distr_nd_5"), deriv_type = dtype, deriv_type_calib = dtype))
}

# all distribution functions with model variables in cut-off values and key parameters, calibrated key parameter (s2)
rmod_distr = rmod_base(
  extra_model = c(
    "  vnorm:    vnorm[tt]    = pnorm(K[tt], 30, 5 + Cons[tt]) + dnorm(Cons[tt], K[tt]/10, 2)",
    "  vlnorm:   vlnorm[tt]   = G(Cons[tt], K[tt]) + dlnorm(K[tt], 3, Cons[tt])",
    "  vunif:    vunif[tt]    = punif(Cons[tt], 0, K[tt]/10) + dunif(Cons[tt], -Cons[tt], K[tt])",
    "  vexp:     vexp[tt]     = pexp(Cons[tt], 10/K[tt]) + dexp(K[tt], Cons[tt]/50)",
    "  vgamma:   vgamma[tt]   = pgamma(Cons[tt], 3, rate = K[tt]/20) + dgamma(Cons[tt], Cons[tt], K[tt]/10) + gamma(Cons[tt])",
    "  vbeta:    vbeta[tt]    = pbeta(Cons[tt]/(Cons[tt] + K[tt]), 2, 3) + dbeta(Cons[tt]/K[tt], Cons[tt], 4)",
    "  vgenbeta: vgenbeta[tt] = pgenbeta(Cons[tt], 2, 3, max = K[tt]/5) + dgenbeta(Cons[tt], Cons[tt], 3, 0, K[tt]/5)"
  ),
  extra_func  = "  G = function(x, k) plnorm(x, log(k)/2, s2)",
  extra_calib = "  s2: vlnorm0 = 0.04",
  extra_guess = "  s2 = 0.5"
)
file_distr = write_rmod(rmod_distr, "distr_all")

distr_vars = c("K", "Cons", "vnorm", "vlnorm", "vunif", "vexp", "vgamma", "vbeta", "vgenbeta")

run_distr = function(...) {
  env = new.env()
  compileRmod(file_distr, run = FALSE, use_cache = FALSE, verbose = FALSE, envir = env, ...)
  utils::capture.output({
    calib(envir = env, print_info = FALSE, verbose = "error_only")
    env$K[1] = env$K0 * 0.95
    dynsolve(envir = env, verbose = "error_only")
  })
  return(c(s2 = env$s2, unlist(lapply(distr_vars, function(v) env[[v]][c(1, 10)]))))
}

res_r_deriv = run_distr(deriv_type = "Deriv", deriv_type_calib = "Deriv")
expect_equal(as.numeric(res_r_deriv["s2"]), 0.457759189, tolerance = 1e-8)

if (requireNamespace("dual", quietly = TRUE)) {
  expect_equal(run_distr(deriv_type = "AD", deriv_type_calib = "AD"), res_r_deriv, tolerance = 1e-10)

  # user-added functions in Rmod_allowed_funcs + Deriv::drule also work in R AD (both package and prerun-defined functions)
  # my_ext uses as.numeric(), which fails on dual objects unless lifted via its Deriv::drule
  rmod_user_drule = c(
    "prerun:",
    "  my_ext  = function(x, p = 2) as.numeric(x)^p",
    "  my_pure = function(x) x^2 + 1",
    "  e = Rmod::Rmod_allowed_funcs; e[['pt']] = TRUE; e[['my_ext']] = TRUE; e[['my_pure']] = TRUE",
    "  d = Deriv::drule; d[['pt']] = alist(q = dt(q, df)); d[['my_ext']] = alist(x = p * x^(p - 1), p = x^p * log(x))",
    rmod_base(
      extra_model = "  vuser: vuser[tt] = pt(Cons[tt], 5) + my_ext(Cons[tt], c_ext) + my_pure(Cons[tt])",
      extra_calib = "  c_ext: vuser0 = 15",
      extra_guess = "  c_ext = 1"
    )
  )
  file_user_drule = write_rmod(rmod_user_drule, "user_drule_ad")

  # native dual functions and functions without drule are not lifted
  expect_false(any(c("log", "gamma", "my_pure") %in% Rmod:::distr_dual_used("log(x) + gamma(x) + my_pure(x)")))

  # Deriv looks up external functions on the search path (globalenv), while AD also finds functions defined in a local envir
  assign("my_ext", function(x, p = 2) as.numeric(x)^p, envir = globalenv())
  assign("my_pure", function(x) x^2 + 1, envir = globalenv())
  on.exit({
    rm(list = intersect(c("my_ext", "my_pure"), ls(envir = globalenv())), envir = globalenv())
    rm(list = intersect(c("pt", "my_ext", "my_pure"), ls(envir = Rmod::Rmod_allowed_funcs)), envir = Rmod::Rmod_allowed_funcs)
    rm(list = intersect(c("pt", "my_ext"), ls(envir = Deriv::drule)), envir = Deriv::drule)
  }, add = TRUE)

  eval_user_drule = function(env) {
    utils::capture.output({
      calib(envir = env, print_info = FALSE, verbose = "error_only")
      env$K[1] = env$K0 * 0.95
      dynsolve(envir = env, verbose = "error_only")
    })
    return(c(c_ext = env$c_ext, vuser = env$vuser[c(1, 10)]))
  }

  env_ud_deriv = new.env()
  compileRmod(file_user_drule, run = FALSE, use_cache = FALSE, verbose = FALSE, envir = env_ud_deriv, deriv_type = "Deriv", deriv_type_calib = "Deriv")
  res_ud_deriv = eval_user_drule(env_ud_deriv)

  # remove global copies to verify AD resolves functions defined in the local envir (prerun) as well as package functions (stats::pt)
  rm(list = c("my_ext", "my_pure"), envir = globalenv())

  env_ud_ad = new.env()
  m_ud_ad   = compileRmod(file_user_drule, run = FALSE, use_cache = FALSE, verbose = FALSE, envir = env_ud_ad, deriv_type = "AD", deriv_type_calib = "AD")
  expect_equal(eval_user_drule(env_ud_ad), res_ud_deriv, tolerance = 1e-10)

  # repeated loadRmodobj() in the same envir must not double-wrap my_ext
  loadRmodobj(m_ud_ad, envir = env_ud_ad, verbose = FALSE)
  expect_false(is.function(attr(attr(env_ud_ad$my_ext, "rmod_orig"), "rmod_orig")))
  expect_equal(eval_user_drule(env_ud_ad), res_ud_deriv, tolerance = 1e-10)

  # clean up immediately so later tests see untouched global environments
  rm(list = c("pt", "my_ext", "my_pure"), envir = Rmod::Rmod_allowed_funcs)
  rm(list = c("pt", "my_ext"), envir = Deriv::drule)
}

if (requireNamespace("BH", quietly = TRUE)) {
  expect_equal(run_distr(cpp = TRUE, deriv_type = "Deriv", deriv_type_calib = "Deriv"), res_r_deriv, tolerance = 1e-10)
  expect_equal(run_distr(cpp = TRUE, deriv_type = "AD", deriv_type_calib = "AD"), res_r_deriv, tolerance = 1e-10)
}

# C++ versions (distributions.h) ---------------

if (requireNamespace("BH", quietly = TRUE)) {

  pkg_cppflags_save = Sys.getenv("PKG_CPPFLAGS")
  Sys.setenv(PKG_CPPFLAGS = paste0("-I", shQuote(system.file("resources", package = "Rmod"))))
  Rcpp::sourceCpp("distributions_harness.cpp", env = (env_cpp = new.env()))
  Sys.setenv(PKG_CPPFLAGS = pkg_cppflags_save)

  # double versions vs. R (incl. boundaries of the support, limit cases and invalid parameters)
  cmp_cpp = function(fname, grid) {
    a  = as.matrix(expand.grid(grid))
    r  = suppressWarnings(apply(a, 1, function(row) do.call(rfun(fname), as.list(unname(row)))))
    expect_equal(env_cpp$distr_eval(fname, a), r, tolerance = 1e-12, info = fname)
  }

  sp  = c(-Inf, -1, 0, 0.3, 1, 2.5, 10, Inf, NaN)
  pos = c(-1, 0, 0.4, 1, 3.7, Inf)
  loc = c(-Inf, -1, 0, 1.2, Inf)
  u   = c(-0.5, 0, 1e-10, 0.2, 0.5, 0.99, 1, 1.5)
  gb  = list(c(sp, -0.5, 0.75, 2), c(0.4, 1, 3.7), c(0.4, 1, 3.7), c(-1, 0, 0.5), c(1, 2.5))

  cmp_cpp("dnorm",    list(sp, loc, pos))
  cmp_cpp("pnorm",    list(sp, loc, pos))
  cmp_cpp("dlnorm",   list(sp, loc, pos))
  cmp_cpp("plnorm",   list(sp, loc, pos))
  cmp_cpp("dunif",    list(sp, loc, loc))
  cmp_cpp("punif",    list(sp, loc, loc))
  cmp_cpp("dexp",     list(sp, pos))
  cmp_cpp("pexp",     list(sp, pos))
  cmp_cpp("dgamma",   list(sp, pos, pos))
  cmp_cpp("pgamma",   list(sp, pos, pos))
  cmp_cpp("dbeta",    list(u, pos, pos))
  cmp_cpp("pbeta",    list(u, pos, pos))
  cmp_cpp("dgenbeta", gb)
  cmp_cpp("pgenbeta", gb)
  cmp_cpp("gamma",    list(c(-2.5, -2, -0.5, 0, 0.3, 1, 4, 10.5, 171, 200, NaN)))
  cmp_cpp("digamma",  list(c(-2.5, -2, -0.5, 0, 0.3, 1, 4, 10.5, 1e10, NaN)))

  # random arguments in the interior of the support
  set.seed(1)
  nn = 500
  cmp_cpp_rand = function(fname, a) expect_equal(env_cpp$distr_eval(fname, a), apply(a, 1, function(row) do.call(rfun(fname), as.list(unname(row)))), tolerance = 1e-12, info = fname)
  cmp_cpp_rand("pgamma", cbind(rexp(nn, 0.2), rexp(nn, 0.3) + 0.01, rexp(nn) + 0.01))
  cmp_cpp_rand("dgamma", cbind(rexp(nn, 0.2), rexp(nn, 0.3) + 0.01, rexp(nn) + 0.01))
  cmp_cpp_rand("pbeta",  cbind(runif(nn), rexp(nn, 0.2) + 0.01, rexp(nn, 0.2) + 0.01))
  cmp_cpp_rand("dbeta",  cbind(runif(nn), rexp(nn, 0.2) + 0.01, rexp(nn, 0.2) + 0.01))
  cmp_cpp_rand("pnorm",  cbind(rnorm(nn, 0, 10), rnorm(nn), rexp(nn) + 0.01))
  cmp_cpp_rand("plnorm", cbind(rexp(nn, 0.1), rnorm(nn), rexp(nn) + 0.01))

  # AutoDiff vs. derivative rules (Deriv)
  for (fname in names(test_args)) {
    vals = test_args[[fname]]
    g    = env_cpp$distr_grad(fname, unlist(vals))
    symb = deriv_symb(fname, vals)
    expect_equal(g[1], do.call(rfun(fname), vals), tolerance = 1e-12, info = fname)
    if (fname %in% names(noderiv_args)) {
      expect_true(all(is.nan(g[-1])), info = fname) # derivative w.r.t. argument without derivative rule
    } else {
      expect_equal(g[-1], unname(symb), tolerance = 1e-12, info = fname)
    }
  }
  expect_equal(env_cpp$distr_grad("gamma", 2.7), c(gamma(2.7), gamma(2.7) * digamma(2.7)), tolerance = 1e-12)

  # AutoDiff with mixed argument types
  expect_equal(env_cpp$distr_mixed(0.3, 0.1, 0.7), c(pnorm(0.6, 0.1, 0.7), 2 * dnorm(0.6, 0.1, 0.7), 0.6 * dnorm(0.6, 0.1, 0.7)))

  # parallel evaluation (invalid arguments return NaN instead of throwing)
  res_par = env_cpp$distr_parallel(1e5)
  expect_equal(res_par[2:3], c(1e5, 1e5))
  expect_equal(env_cpp$distr_parallel(1e5), res_par)
}

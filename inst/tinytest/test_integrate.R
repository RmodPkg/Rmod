# Test: Numerical integration (integrate(), Leibniz rule via Deriv, dual AD in R, Boost Gauss-Kronrod & Eigen AD in C++)

source("helper.R", local = TRUE)

# Unit tests -----------------------------------

# C++ translation of Inf / -Inf
expect_identical(Rmod:::R2Cpp_expr("f(x, Inf) + g(-Inf, x)"), "f(x, std::numeric_limits<double>::infinity()) + g(-std::numeric_limits<double>::infinity(), x)")

# C++ header detection (only included if Rmod::integrate / Rmod::integrate_ad is used)
expect_identical(Rmod:::int_cpp_head("y = x + 1;")[["head"]], character(0))
expect_false(Rmod:::int_cpp_head("y = x + 1;")[["boost"]])
if (requireNamespace("BH", quietly = TRUE)) {
  expect_true(Rmod:::int_cpp_head("y = Rmod::integrate(f, a, b);")[["boost"]])
  expect_true(Rmod:::int_cpp_head("y = Rmod::integrate_ad(f, a, b, w);")[["boost"]])
  expect_identical(Rmod:::int_cpp_head("y = Rmod::integrate(f, a, b);")[["head"]][1], "#include \"integrate.h\"")
}

# R numerical integration helper (non-AD)
env_num = new.env()
eval(parse(text = Rmod:::gen_int_helper_code(use_ad = FALSE)), envir = env_num)

f_lnorm = function(x) x * dlnorm(x, 0, 0.5)
exact_lnorm = function(a, b) {
  F = function(u) {
    if (u <= 0) return(0)
    if (is.infinite(u)) return(exp(0.5^2 / 2))
    exp(0.5^2 / 2) * pnorm((0.5^2 - log(u)) / 0.5, lower.tail = FALSE)
  }
  F(b) - F(a)
}

expect_equal(env_num$.Rmod_integrate(f_lnorm, 0.7, Inf), exact_lnorm(0.7, Inf), tolerance = 1e-10)
expect_equal(env_num$.Rmod_integrate(f_lnorm, 0.3, 1.5), exact_lnorm(0.3, 1.5), tolerance = 1e-10)
expect_equal(env_num$.Rmod_integrate(f_lnorm, 1.5, 0.3), -exact_lnorm(0.3, 1.5), tolerance = 1e-10)
expect_equal(env_num$.Rmod_integrate(f_lnorm, Inf, 0.7), -exact_lnorm(0.7, Inf), tolerance = 1e-10)
expect_equal(env_num$.Rmod_integrate(dnorm, -Inf, 0.4), pnorm(0.4), tolerance = 1e-10)
expect_equal(env_num$.Rmod_integrate(dnorm, 0.4, -Inf), -pnorm(0.4), tolerance = 1e-10)
expect_equal(env_num$.Rmod_integrate(dnorm, -Inf, Inf), 1.0, tolerance = 1e-10)
expect_equal(env_num$.Rmod_integrate(f_lnorm, 0.7, 0.7), 0.0)
expect_true(is.nan(env_num$.Rmod_integrate(f_lnorm, Inf, Inf)))
expect_true(is.nan(env_num$.Rmod_integrate(f_lnorm, -Inf, -Inf)))
expect_true(is.nan(env_num$.Rmod_integrate(f_lnorm, NaN, Inf)))
expect_true(is.nan(env_num$.Rmod_integrate(f_lnorm, 0.5, NaN)))

# scalar if/else integrand (non-vectorized)
f_branch = function(x) if (x < 0.5) x else x^2
expect_equal(env_num$.Rmod_integrate(f_branch, 0, 1), 0.5^2 / 2 + (1 - 0.5^3) / 3, tolerance = 1e-10)

# R numerical integration helper (dual AD)
if (requireNamespace("dual", quietly = TRUE)) {
  env_ad = new.env()
  eval(parse(text = Rmod:::gen_dual_lift_code(c("dlnorm", "dnorm"))), envir = env_ad)
  eval(parse(text = Rmod:::gen_int_helper_code(use_ad = TRUE)), envir = env_ad)

  # explicit dual bounds + dual extra arguments
  h = function(x, w1, w2) (x - w1)^2 * exp(-w2 * x)
  a_d  = dual::dual(0.3, c(1, 0, 0, 0))
  b_d  = dual::dual(1.7, c(0, 1, 0, 0))
  w1_d = dual::dual(0.8, c(0, 0, 1, 0))
  w2_d = dual::dual(1.2, c(0, 0, 0, 1))
  res_ad = env_ad$.Rmod_integrate(h, a_d, b_d, w1_d, w2_d)

  eps = 1e-6
  vals = c(0.3, 1.7, 0.8, 1.2)
  fd = vapply(1:4, function(i) {
    v1 = vals; v1[i] = v1[i] + eps
    v0 = vals; v0[i] = v0[i] - eps
    (env_num$.Rmod_integrate(h, v1[1], v1[2], v1[3], v1[4]) -
     env_num$.Rmod_integrate(h, v0[1], v0[2], v0[3], v0[4])) / (2 * eps)
  }, numeric(1))
  expect_equal(res_ad@f, env_num$.Rmod_integrate(h, 0.3, 1.7, 0.8, 1.2), tolerance = 1e-10)
  expect_equal(res_ad@grad, fd, tolerance = 1e-7)

  # implicitly captured dual parameter in envir (as in calib AD) with constant bounds (0, Inf)
  env_ad$sig = dual::dual(0.5, c(1))
  env_ad$xg  = function(x) x * dlnorm(x, 0, sig)
  environment(env_ad$xg) = env_ad
  res_cap = env_ad$.Rmod_integrate(env_ad$xg, 0, Inf)
  expect_equal(res_cap@f, exp(0.5^2 / 2), tolerance = 1e-10)
  expect_equal(res_cap@grad, 0.5 * exp(0.5^2 / 2), tolerance = 1e-8)

  # equal bounds a == b with dual bounds: val = 0, grad = f(a) * (db - da)
  res_eq = env_ad$.Rmod_integrate(function(x) x^2, dual::dual(2, c(1, 0)), dual::dual(2, c(0, 1)))
  expect_equal(res_eq@f, 0.0)
  expect_equal(res_eq@grad, c(-4, 4))

  # NaN bound with dual returns NaN value & grad
  res_nan = env_ad$.Rmod_integrate(function(x) x^2, dual::dual(NaN, c(1, 0)), 1.0)
  expect_true(is.nan(res_nan@f) && all(is.nan(res_nan@grad)))
}

# Model & C++ tests ----------------------------

if (!at_home() && Sys.getenv("R_COVR") != "true") exit_file("Skipping long-running tests on CRAN!")

# C++ unit harness (integrate.h)
if (requireNamespace("BH", quietly = TRUE)) {
  pkg_cppflags_save = Sys.getenv("PKG_CPPFLAGS")
  Sys.setenv(PKG_CPPFLAGS = paste0("-I", shQuote(system.file("resources", package = "Rmod"))))
  Rcpp::sourceCpp("integrate_harness.cpp", env = (env_cpp = new.env()))
  Sys.setenv(PKG_CPPFLAGS = pkg_cppflags_save)

  bmat = rbind(
    c(0.7, Inf),
    c(0.3, 1.5),
    c(1.5, 0.3),
    c(Inf, 0.7),
    c(0.7, 0.7),
    c(Inf, Inf),
    c(-Inf, -Inf),
    c(NaN, Inf),
    c(0.5, NaN)
  )
  cpp_vals = env_cpp$int_eval_bounds(bmat)
  r_vals   = apply(bmat, 1, function(r) env_num$.Rmod_integrate(f_lnorm, r[1], r[2]))
  expect_equal(cpp_vals, r_vals, tolerance = 1e-10)

  # AutoDiff 4-argument gradient vs finite differences
  g4 = env_cpp$int_ad_grad(0.3, 1.7, 0.8, 1.2)
  h_r = function(x, w1, w2) (x - w1)^2 * exp(-w2 * x)
  eps = 1e-6
  vals = c(0.3, 1.7, 0.8, 1.2)
  fd4 = vapply(1:4, function(i) {
    v1 = vals; v1[i] = v1[i] + eps
    v0 = vals; v0[i] = v0[i] - eps
    (env_num$.Rmod_integrate(h_r, v1[1], v1[2], v1[3], v1[4]) -
     env_num$.Rmod_integrate(h_r, v0[1], v0[2], v0[3], v0[4])) / (2 * eps)
  }, numeric(1))
  expect_equal(g4[1], env_num$.Rmod_integrate(h_r, 0.3, 1.7, 0.8, 1.2), tolerance = 1e-10)
  expect_equal(g4[-1], fd4, tolerance = 1e-7)

  # AutoDiff with infinite upper bound & AD lower bound + AD extra arg
  g_inf = env_cpp$int_ad_inf(0.7, 0.5)
  part_exp_exact = function(r, s) exp(s^2 / 2) * pnorm((s^2 - log(r)) / s)
  fd_r = (part_exp_exact(0.7 + eps, 0.5) - part_exp_exact(0.7 - eps, 0.5)) / (2 * eps)
  fd_s = (part_exp_exact(0.7, 0.5 + eps) - part_exp_exact(0.7, 0.5 - eps)) / (2 * eps)
  expect_equal(g_inf, c(part_exp_exact(0.7, 0.5), fd_r, fd_s), tolerance = 1e-7)

  # AutoDiff with NaN bound
  expect_true(all(is.nan(env_cpp$int_ad_nan(0.5))))

  # OpenMP parallel evaluation (thread safety & non-throwing NaN handling)
  res_par = env_cpp$int_parallel(2000)
  expect_equal(res_par[2:3], c(2000, 2000))
  expect_equal(env_cpp$int_parallel(2000), res_par)
}

# separate directory (on-the-fly C++ compilation clears tempdir())
path_int = paste0(path_tmp, "_int")
dir.create(path_int, showWarnings = FALSE)

write_rmod = function(txt, name) {
  rmod_file = file.path(path_int, paste0(name, ".Rmod"))
  writeLines(txt, rmod_file)
  return(rmod_file)
}

rmod_base = function(extra_model = NULL, extra_func = NULL, extra_calib = NULL, extra_guess = NULL, extra_dim = NULL) c(
  if (!is.null(extra_dim)) c("dim:", extra_dim),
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

# Compile-time error checks (grammar & logic)
expect_error(compile_quiet(write_rmod(rmod_base("  v: v[tt] = integrate(g, Cons[tt])", "  g = function(x) dnorm(x)"), "int_err_1")), class = "grammar_error")
expect_error(compile_quiet(write_rmod(rmod_base("  v: v[tt] = integrate(dnorm, Cons[tt], Inf)"), "int_err_2")), class = "grammar_error")
expect_error(compile_quiet(write_rmod(rmod_base("  v: v[tt] = integrate(undef, 0, Cons[tt])"), "int_err_3")), class = "grammar_error")
expect_error(compile_quiet(write_rmod(rmod_base("  v: v[tt] = integrate(f0, 0, Cons[tt])", "  f0 = function() 1"), "int_err_4")), class = "grammar_error")
expect_error(compile_quiet(write_rmod(rmod_base("  v: v[tt] = integrate(g, 0, Cons[tt], K[tt])", "  g = function(x) dnorm(x)"), "int_err_5")), class = "grammar_error")
expect_error(compile_quiet(write_rmod(rmod_base("  v: v[tt] = integrate(h, 0, Cons[tt])", "  h = function(x, w) x * w"), "int_err_6")), class = "grammar_error")
expect_error(compile_quiet(write_rmod(rmod_base("  v: v[tt] = integrate(h, 0, Cons[tt], z = K[tt])", "  h = function(x, w) x * w"), "int_err_7")), class = "grammar_error")
expect_error(compile_quiet(write_rmod(rmod_base("  integrate: integrate[tt] = Cons[tt]"), "int_err_8")), class = "grammar_error")

# noderiv checks inside integrand (pgamma shape: ok if fixed, logic_error if variable or calibrated)
for (dtype in c("Deriv", "AD")) {
  expect_silent(compile_quiet(write_rmod(rmod_base("  v: v[tt] = integrate(f, 0, Cons[tt])", "  f = function(x) pgamma(x, s, 2)", extra_calib = "  s = 2"), "int_nd_ok"),
                              deriv_type = dtype, deriv_type_calib = dtype))
  expect_error(compile_quiet(write_rmod(rmod_base("  v: v[tt] = integrate(f, 0, Cons[tt], K[tt])", "  f = function(x, k) pgamma(x, k, 2)"), "int_nd_var"),
                             deriv_type = dtype, deriv_type_calib = dtype), class = "logic_error")
  expect_error(compile_quiet(write_rmod(rmod_base("  v: v[tt] = integrate(f, 0, Cons[tt])", "  f = function(x) pgamma(x, s, 2)", extra_calib = "  s: v0 = 1.5"), "int_nd_cal"),
                             deriv_type = dtype, deriv_type_calib = dtype), class = "logic_error")
}

# DMP-style model: numerical integrate() vs analytical closed-form (incl. calibrated distribution parameter sig)
dmp_common = c(
  "dim:",
  "  tt = 1:40",
  "model:",
  "  q := A * theta[tt]^(-eta)",
  "  [[XE_EQ]]",
  "  phi: (1 + r) * phi[tt] = p[tt] + (1 - pin) * phi[tt+1]",
  "  theta: (1 - omega) * phi[tt+1] * (1 - R[tt+1]) = p[tt] * vac / q",
  "  R: p[tt] * R[tt] - z[tt] - omega / (1 - omega) * p[tt] * vac * theta[tt] +",
  "     (1 - pin) * phi[tt+1] * (R[tt] - R[tt+1]) +",
  "     pin * phi[tt+1] * (1 - G(R[tt+1])) * (xe[tt+1] - R[tt+1]) = 0",
  "  u|predet: u[tt+1] = u[tt] + pin * G(R[tt]) * (1 - u[tt]) - theta[tt] * q * u[tt]",
  "func:",
  "  g = function(x) dlnorm(x, mu, sig)",
  "  G = function(x) plnorm(x, mu, sig)",
  "  [[EXTRA_FUNC]]",
  "calib:",
  "  p0 = 1; z0 = 0.5; vac = 0.2; r = 0.03; omega = 0.5; eta = 0.5; A = 0.5; mu = 0",
  "  sig: theta0 = 3.0",
  "  pin: u0 = 0.015"
)

file_dmp_closed = write_rmod(
  sub("[[EXTRA_FUNC]]", "cdf = function(x) pnorm((mu + sig^2 - log(x)) / sig)", fixed = TRUE,
      sub("[[XE_EQ]]", "xe: xe[tt] = (exp(mu + sig^2 / 2) * cdf(R[tt])) / (1 - G(R[tt]))", fixed = TRUE, dmp_common)),
  "dmp_closed"
)
file_dmp_int = write_rmod(
  sub("[[EXTRA_FUNC]]", "xg = function(x) x * g(x)", fixed = TRUE,
      sub("[[XE_EQ]]", "xe: xe[tt] = integrate(xg, R[tt], Inf) / (1 - G(R[tt]))", fixed = TRUE, dmp_common)),
  "dmp_int"
)

run_dmp = function(file, ...) {
  env = new.env()
  compileRmod(file, run = FALSE, use_cache = FALSE, verbose = FALSE, envir = env, ...)
  utils::capture.output({
    calib(envir = env, print_info = FALSE, verbose = "error_only")
    env$p[] = env$p0 * (1 - 0.05 * 0.8^(0:(env$tend - 1)))
    dynsolve(envir = env, verbose = "error_only")
  })
  return(c(sig = env$sig, pin = env$pin, R0 = env$R0, xe0 = env$xe0,
           u = env$u[c(1, 10)], theta = env$theta[c(1, 10)], R = env$R[c(1, 10)], xe = env$xe[c(1, 10)]))
}

ref_dmp = run_dmp(file_dmp_closed, deriv_type = "Deriv", deriv_type_calib = "Deriv")
expect_equal(run_dmp(file_dmp_int, deriv_type = "Deriv", deriv_type_calib = "Deriv"), ref_dmp, tolerance = 1e-10)
if (requireNamespace("dual", quietly = TRUE)) {
  expect_equal(run_dmp(file_dmp_int, deriv_type = "AD", deriv_type_calib = "AD"), ref_dmp, tolerance = 1e-10)
}
if (requireNamespace("BH", quietly = TRUE)) {
  expect_equal(run_dmp(file_dmp_int, cpp = TRUE, deriv_type = "Deriv", deriv_type_calib = "Deriv"), ref_dmp, tolerance = 1e-10)
  expect_equal(run_dmp(file_dmp_int, cpp = TRUE, deriv_type = "AD", deriv_type_calib = "AD"), ref_dmp, tolerance = 1e-10)
}

# Comprehensive model: extra variable args, named args, -Inf/Inf, if/else integrand, partial() of integral (2nd deriv),
# calib target with integrate(), := aux term, sum_i() multidimensional, nested integrate() in bound
rmod_full = rmod_base(
  extra_dim = c("  tt = 1:30", "  i = 1:2"),
  extra_model = c(
    "  aux_i := integrate(h, Cons[tt] / 5, K[tt] / 10, w2 = Cons[tt] / 3, w1 = K[tt] / 30)",
    "  v1: v1[tt] = aux_i + integrate(gn, -Inf, Cons[tt] / 3) + integrate(gn, -Inf, Inf)",
    "  v2: v2[tt] = part_w(Cons[tt] / 5, K[tt] / 30) + dpart_r(Cons[tt] / 5, K[tt] / 30) + dpart_w(Cons[tt] / 5, K[tt] / 30)",
    "  v3: v3[tt] = integrate(f_if, 0, Cons[tt] / 2) + integrate(gn, integrate(gn, -Inf, Cons[tt] / 5), Inf)",
    "  v4: v4[tt] = sum_i(integrate(h, a_vec[i], Cons[tt] / 2, K[tt] / 30, 0.5), i = 1:2)"
  ),
  extra_func = c(
    "  gn      = function(x) dnorm(x, mu_n, sd_n)",
    "  h       = function(x, w1, w2) (x - w1)^2 * exp(-w2 * x) * sd_n",
    "  f_if    = function(x) if (x < 0.5) x else 0.25 + x^2",
    "  part_w  = function(r, w) integrate(h, r, Inf, w, 1.0)",
    "  dpart_r = partial(part_w, r)",
    "  dpart_w = partial(part_w, w)"
  ),
  extra_calib = c(
    "  mu_n = 0.1",
    "  a_vec[i] = 0.2 * i | i = 1:2",
    "  sd_n: integrate(gn, -Inf, 0.6) = 0.8"
  ),
  extra_guess = c(
    "  sd_n = 0.6",
    "  v1 = 1; v2 = 1; v3 = 1; v4 = 1"
  )
)
file_full = write_rmod(rmod_full, "int_full")
full_vars = c("K", "Cons", "v1", "v2", "v3", "v4")

run_full = function(...) {
  env = new.env()
  compileRmod(file_full, run = FALSE, use_cache = FALSE, verbose = FALSE, envir = env, ...)
  utils::capture.output({
    calib(envir = env, print_info = FALSE, verbose = "error_only")
    env$K[1] = env$K0 * 0.95
    dynsolve(envir = env, verbose = "error_only")
  })
  return(c(sd_n = env$sd_n, unlist(lapply(full_vars, function(v) env[[v]][c(1, 10)]))))
}

res_full_ref = run_full(deriv_type = "Deriv", deriv_type_calib = "Deriv")
# verify sd_n satisfies pnorm(0.6, 0.1, sd_n) == 0.8 => sd_n == 0.5 / qnorm(0.8)
expect_equal(as.numeric(res_full_ref["sd_n"]), 0.5 / qnorm(0.8), tolerance = 1e-8)

# calib_elim_explicit = TRUE works cleanly with integrate()
expect_equal(run_full(deriv_type = "Deriv", deriv_type_calib = "Deriv", calib_elim_explicit = TRUE), res_full_ref, tolerance = 1e-10)

if (requireNamespace("dual", quietly = TRUE)) {
  expect_equal(run_full(deriv_type = "AD", deriv_type_calib = "AD"), res_full_ref, tolerance = 1e-9)
}
if (requireNamespace("BH", quietly = TRUE)) {
  expect_equal(run_full(cpp = TRUE, deriv_type = "Deriv", deriv_type_calib = "Deriv"), res_full_ref, tolerance = 1e-9)
  expect_equal(run_full(cpp = TRUE, deriv_type = "AD", deriv_type_calib = "AD"), res_full_ref, tolerance = 1e-9)
}

# write = TRUE: standalone R scripts and R/C++ package generation
path_scr = file.path(path_int, "scripts_standalone")
utils::capture.output(compileRmod(file_dmp_int, write = TRUE, writepath = path_scr, standalone = TRUE, cpp = FALSE,
                                  noinstall = TRUE, use_cache = FALSE, verbose = FALSE, deriv_type = "Deriv", deriv_type_calib = "Deriv"))
expect_true(file.exists(file.path(path_scr, "funcs.R")))
env_scr = new.env()
sys.source(file.path(path_scr, "funcs.R"), envir = env_scr)
sys.source(file.path(path_scr, "init.R"), envir = env_scr)
sys.source(file.path(path_scr, "calib.R"), envir = env_scr)
utils::capture.output(calib(envir = env_scr, print_info = FALSE, verbose = "error_only"))
expect_equal(env_scr$sig, as.numeric(ref_dmp["sig"]), tolerance = 1e-10)

if (requireNamespace("BH", quietly = TRUE)) {
  path_pkg = file.path(path_int, "pkg_cpp")
  utils::capture.output(compileRmod(file_dmp_int, write = TRUE, writepath = path_pkg, standalone = FALSE, cpp = TRUE,
                                    noinstall = TRUE, use_cache = FALSE, verbose = FALSE, deriv_type = "Deriv", deriv_type_calib = "AD"))
  pkgdir = file.path(path_pkg, "dmpintcpp")
  expect_true(file.exists(file.path(pkgdir, "src", "integrate.h")))
  descr_txt = readLines(file.path(pkgdir, "DESCRIPTION"))
  expect_true(any(grepl("BH", descr_txt, fixed = TRUE)))
  ns_txt = readLines(file.path(pkgdir, "NAMESPACE"))
  expect_false(any(grepl("Rmod_int__", ns_txt, fixed = TRUE)))
}

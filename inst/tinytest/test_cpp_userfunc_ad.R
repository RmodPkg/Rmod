# Test: User functions in C++ with automatic differentiation (argument types follow the call site)

source("helper.R", local = TRUE)

# Unit tests -----------------------------------

# generated C++ code (AD): template arguments, arguments keep their type, return value and if/else branches via _Tc()
f_ad_str = c(
  "function (x, y)",
  "{",
  "    .e1 <- x^2",
  "    .e2 <- alpha * 3",
  "    if (y > 0) .e1 * y + .e2 else .e2",
  "}"
)
code = Rmod:::funcR2cpp_("f", f_ad_str, "alpha", c(f = "alpha, "), NULL, TRUE)

expect_identical(code[1], "template <typename _targ_x, typename _targ_y>\ninline Rmod::ad_t<_targ_x, _targ_y> f(double alpha, const _targ_x& _arg_x, const _targ_y& _arg_y)")
expect_true("\tusing _Tl = Rmod::ad_t<_targ_x, _targ_y>;" %in% code)
expect_true("\tconst Rmod::ad_t<_targ_x>& x = _arg_x;" %in% code)
expect_true("\tconst auto _x1 = Rmod::ad_eval(pow(x, 2.0));" %in% code)
expect_true("\tconst auto _x2 = Rmod::ad_eval(alpha * 3.0);" %in% code)
expect_true("\treturn _Tc((((y > 0.0) ? _Tc(_x1 * y + _x2) : _Tc(_x2))));" %in% code)

# without AD: unchanged
code_noad = Rmod:::funcR2cpp_("g", deparse(function(x) x^2, width.cutoff = 500), "alpha", c(g = "alpha, "), "x", FALSE)
expect_identical(code_noad[1], "inline _T g(double alpha, _T x)")

# Model tests ----------------------------------

if (!at_home() && Sys.getenv("R_COVR") != "true") exit_file("Skipping long-running tests on CRAN!")

# separate directory (on-the-fly C++ compilation clears all files in tempdir())
path_userfunc = paste0(path_tmp, "_userfunc")
dir.create(path_userfunc, showWarnings = FALSE)
file_userfunc = file.path(path_userfunc, "userfunc_ad.Rmod")

# user functions called with model variables (arguments named differently), parameters only, mixed arguments, nested,
# if/else returning a parameter, ignoring the AD argument, expressions as arguments and with distribution functions
writeLines(c(
  "model:",
  "  Cons: Cons[tt+1]/Cons[tt] = betta*(1 + Y_K(K[tt+1]) - delta)",
  "  K|predet: K[tt+1] = (1-delta)*K[tt] + Y(K[tt]) - Cons[tt]",
  "  w1: w1[tt] = G(Cons[tt]) * sc(alpha) + sc(delta) * sc(betta)",
  "  w2: w2[tt] = mixed(K[tt], alpha) + mixed(alpha, Cons[tt]) + mixed(alpha, delta)",
  "  w3: w3[tt] = nest(Cons[tt]) + nest(alpha) * Cons[tt]",
  "  w4: w4[tt] = branch(Cons[tt], alpha) + branch(Cons[tt], -alpha) * K[tt] + branch(alpha, Cons[tt] - 3)",
  "  w5: w5[tt] = ignore_me(K[tt]) * Cons[tt] + ignore_me(K[tt]) * ignore_me(Cons[tt]) + w1[tt]",
  "  w6: w6[tt] = G(2 * K[tt] - Cons[tt]) + dfun(Cons[tt], K[tt]) + dfun(1.5, alpha * 90)",
  "func:",
  "  Y      = function(k) k^alpha",
  "  Y_K    = partial(Y, k)",
  "  G      = function(x) x^2 / 10",
  "  sc     = function(z) z^2 + log(z + 1)",
  "  mixed  = function(a, b) a * b^2 + sc(b) * a",
  "  nest   = function(x) G(x) * sc(x) + Y(x)",
  "  branch = function(x, a) if (a > 0) x^2 else a",
  "  ignore_me = function(x) alpha * 2",
  "  dfun   = function(x, k) plnorm(x, log(k)/2, 0.5) + pgamma(x, 2, k/20)",
  "calib:",
  "  betta = 0.99",
  "  alpha = 1.0/3.0",
  "  delta = 0.025",
  "startguess:",
  "  K    = 29",
  "  Cons = 2.3"
), file_userfunc)

userfunc_vars = c("K", "Cons", paste0("w", 1:6))

run_userfunc = function(...) {
  env = new.env()
  compileRmod(file_userfunc, run = FALSE, use_cache = FALSE, verbose = FALSE, envir = env, ...)
  utils::capture.output({
    calib(envir = env, verbose = "error_only")
    env$K[1] = env$K0 * 0.9
    dynsolve(envir = env, verbose = "error_only")
  })
  return(unlist(lapply(userfunc_vars, function(v) env[[v]][c(1, 2, 20)])))
}

res_userfunc = run_userfunc(deriv_type = "Deriv", deriv_type_calib = "Deriv")

if (requireNamespace("dual", quietly = TRUE)) {
  expect_equal(run_userfunc(deriv_type = "AD", deriv_type_calib = "AD"), res_userfunc, tolerance = 1e-10)
}

if (requireNamespace("BH", quietly = TRUE)) {
  expect_equal(run_userfunc(cpp = TRUE, deriv_type = "Deriv", deriv_type_calib = "Deriv"), res_userfunc, tolerance = 1e-10)
  expect_equal(run_userfunc(cpp = TRUE, deriv_type = "AD", deriv_type_calib = "AD"), res_userfunc, tolerance = 1e-10)
}

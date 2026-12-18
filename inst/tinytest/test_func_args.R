# Test: Function argument normalization (log with base, named arguments for built-in and user functions, C++ warning for external functions)

source("helper.R", local = TRUE)

# Unit tests -----------------------------------

# R2Cpp_expr: log() with 1 or 2 arguments, named/reordered arguments, base = exp(1), and 1-arg built-ins
expect_identical(Rmod:::R2Cpp_expr("log(4) * alpha"), "log(4.0) * alpha")
expect_identical(Rmod:::R2Cpp_expr("log(x = 4 * betta) * alpha"), "log(4.0 * betta) * alpha")
expect_identical(Rmod:::R2Cpp_expr("log(4 * betta, 2) * alpha"), "log(4.0 * betta)/log(2.0) * alpha")
expect_identical(Rmod:::R2Cpp_expr("log(4, base = 10)"), "log(4.0)/log(10.0)")
expect_identical(Rmod:::R2Cpp_expr("log(base = 2, x = 4 * betta)"), "log(4.0 * betta)/log(2.0)")
expect_identical(Rmod:::R2Cpp_expr("log(x * betta, base = exp(1))"), "log(x * betta)")
expect_identical(Rmod:::R2Cpp_expr("log(x * betta, base = exp(x = 1))"), "log(x * betta)")
expect_identical(Rmod:::R2Cpp_expr("a / log(x, base = 2)"), "a/(log(x)/log(2.0))")
expect_identical(Rmod:::R2Cpp_expr("exp(x = a) + sqrt(x = b)"), "exp(a) + sqrt(b)")
expect_identical(Rmod:::R2Cpp_expr("log(log(x = a, base = 2), base = exp(x = b))"), "log(log(a)/log(2.0))/log(exp(b))")
expect_identical(Rmod:::R2Cpp_expr("dnorm(log(x = a, base = 2), sd = exp(x = b))"), "Rmod::dnorm(log(a)/log(2.0), 0.0, exp(b))")

# func_sigs and func_normalize: user functions (named, reordered, nested, 0-arg, preserving names)
sigs = c(Rmod:::func_sigs(list(f = c("a", "b"), g = c("u", "v"), h0 = character(0))), Rmod:::Rmod_builtin_sigs)
norm_in = c(eq1 = "f(b = 2, a = x[tt])", eq2 = "f(b = g(v = y[tt], u = 1), a = log(4, base = 2))", eq3 = "h0()")
norm_out = Rmod:::func_normalize(norm_in, sigs)
expect_identical(names(norm_out), names(norm_in))
expect_identical(unname(norm_out), c("f(x[tt], 2)", "f(log(4)/log(2), g(1, y[tt]))", "h0()"))

# func_argchk: invalid or missing arguments throw grammar_error
orig_dummy = list(list(character(0)), character(0))
expect_error(suppressMessages(utils::capture.output(Rmod:::func_argchk("log(4, foo = 2)", sigs, orig_dummy, "model"))), class = "grammar_error")
expect_error(suppressMessages(utils::capture.output(Rmod:::func_argchk("log(4, 2, 3)", sigs, orig_dummy, "model"))), class = "grammar_error")
expect_error(suppressMessages(utils::capture.output(Rmod:::func_argchk("log(base = 2)", sigs, orig_dummy, "model"))), class = "grammar_error")
expect_error(suppressMessages(utils::capture.output(Rmod:::func_argchk("log(, 2)", sigs, orig_dummy, "model"))), class = "grammar_error")
expect_error(suppressMessages(utils::capture.output(Rmod:::func_argchk("exp(y = 1)", sigs, orig_dummy, "model"))), class = "grammar_error")
expect_error(suppressMessages(utils::capture.output(Rmod:::func_argchk("f(a = 1)", sigs, orig_dummy, "model"))), class = "grammar_error")
expect_error(suppressMessages(utils::capture.output(Rmod:::func_argchk("f(a = 1, c = 2)", sigs, orig_dummy, "model"))), class = "grammar_error")
expect_error(suppressMessages(utils::capture.output(Rmod:::func_argchk("h0(1)", sigs, orig_dummy, "model"))), class = "grammar_error")

# extract_named_arg_calls: finds remaining named args, ignores distributions and partial()
expect_identical(
  Rmod:::extract_named_arg_calls(
    c("y = myfun(b = 1, a = x)", "z = dnorm(x, sd = myfun(b = 2, a = x))", "f_x = partial(f = Y, var = x)"),
    ignore = names(Rmod:::Rmod_distr_sigs)
  ),
  c("myfun(b = 1, a = x)", "myfun(b = 2, a = x)")
)
expect_identical(
  Rmod:::extract_named_arg_calls(c("y = dnorm(x, sd = 2)", "z = f(1, 2)"), ignore = names(Rmod:::Rmod_distr_sigs)),
  character(0)
)

# Model tests ----------------------------------

if (!at_home() && Sys.getenv("R_COVR") != "true") exit_file("Skipping long-running tests on CRAN!")

# separate directory (on-the-fly C++ compilation clears all files in tempdir())
path_fargs = paste0(path_tmp, "_func_args")
dir.create(path_fargs, showWarnings = FALSE)
file_fargs = file.path(path_fargs, "func_args.Rmod")

# model using log() with base & named args, 1-arg built-ins with named args,
# user functions & partial() with named/reordered args in model, func, and calib
writeLines(c(
  "model:",
  "  Cons: Cons[tt+1]/Cons[tt] = betta * (1 + Y_K(k = K[tt+1]) - delta)",
  "  K|predet: K[tt+1] = (1 - delta) * K[tt] + Y(k = K[tt]) - Cons[tt]",
  "  w1: w1[tt] = log(4) * alpha + log(4 * betta, 2) * alpha",
  "  w2: w2[tt] = log(x = 4 * betta) * alpha + log(4, base = 10)",
  "  w3: w3[tt] = log(base = Cons[tt], x = K[tt]) + exp(x = alpha)",
  "  w4: w4[tt] = f(x = w1[tt]) + mix(b = Cons[tt], a = K[tt]) + mix_b(b = Cons[tt], a = K[tt]) + target_p",
  "func:",
  "  Y     = function(k) k^alpha",
  "  Y_K   = partial(Y, k)",
  "  f     = function(x) log(x * betta, base = exp(1))",
  "  inner = function(u, v) log(base = 2, x = u + v)",
  "  mix   = function(a, b) inner(v = b, u = a) * alpha + b",
  "  mix_b = partial(mix, b)",
  "calib:",
  "  betta = 0.99",
  "  alpha = 1.0/3.0",
  "  delta: log(delta, base = 2) = log(0.025, base = 2)",
  "  target_p: mix(b = 2, a = target_p) = mix(12 * alpha, 2)",
  "startguess:",
  "  K        = 29",
  "  Cons     = 2.3",
  "  delta    = 0.03",
  "  target_p = 3"
), file_fargs)

fargs_vars = c("K", "Cons", "w1", "w2", "w3", "w4")

run_fargs = function(...) {
  env = new.env()
  compileRmod(file_fargs, run = FALSE, use_cache = FALSE, verbose = FALSE, envir = env, ...)
  utils::capture.output({
    calib(envir = env, verbose = "error_only")
    env$K[1] = env$K0 * 0.9
    dynsolve(envir = env, verbose = "error_only")
  })
  return(c(delta = as.numeric(env$delta), target_p = as.numeric(env$target_p), unlist(lapply(fargs_vars, function(v) env[[v]][c(1, 2, 20)]))))
}

res_r = run_fargs(deriv_type = "Deriv", deriv_type_calib = "Deriv")
expect_equal(unname(res_r["delta"]), 0.025, tolerance = 1e-7)
expect_equal(unname(res_r["target_p"]), 4, tolerance = 1e-7)

# explicit elimination in calib with log(delta, base = 2)
expect_equal(run_fargs(deriv_type = "Deriv", deriv_type_calib = "Deriv", calib_elim_explicit = TRUE), res_r, tolerance = 1e-10)

if (requireNamespace("dual", quietly = TRUE)) {
  expect_equal(run_fargs(deriv_type = "AD", deriv_type_calib = "AD"), res_r, tolerance = 1e-10)
}

expect_equal(run_fargs(cpp = TRUE, deriv_type = "Deriv", deriv_type_calib = "Deriv"), res_r, tolerance = 1e-10)
expect_equal(run_fargs(cpp = TRUE, deriv_type = "AD", deriv_type_calib = "AD"), res_r, tolerance = 1e-10)

# warning for external function in Rmod_allowed_funcs called with named arguments (even when cpp = FALSE)
file_ext = file.path(path_fargs, "ext_named.Rmod")
writeLines(c(
  "model:",
  "  x: x[tt] = Rmod_test_extfun(b = 2, a = alpha)",
  "calib:",
  "  alpha = 3"
), file_ext)

run_ext_named = function() {
  Rmod_allowed_funcs[["Rmod_test_extfun"]] = TRUE
  assign("Rmod_test_extfun", function(a, b) a + 10 * b, envir = globalenv())
  on.exit({
    rm("Rmod_test_extfun", envir = Rmod_allowed_funcs)
    if (exists("Rmod_test_extfun", envir = globalenv(), inherits = FALSE)) rm("Rmod_test_extfun", envir = globalenv())
  }, add = TRUE)

  env_ext = new.env()
  msgs = character(0)
  withCallingHandlers(
    compileRmod(file_ext, run = FALSE, cpp = FALSE, use_cache = FALSE, verbose = FALSE, envir = env_ext),
    message = function(m) {
      msgs <<- c(msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  utils::capture.output(calib(envir = env_ext, verbose = "error_only"))
  return(list(msgs = msgs, x0 = env_ext$x0))
}

res_ext = run_ext_named()
expect_true(any(grepl("cannot be translated to C\\+\\+", res_ext$msgs)))
expect_equal(res_ext$x0, 23, tolerance = 1e-10)

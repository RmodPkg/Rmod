# Test: Parameters that are only declared and used in the 'calib' block (calib-only parameters)

source("helper.R", local = TRUE)

if (!at_home() && Sys.getenv("R_COVR") != "true") exit_file("Skipping long-running tests on CRAN!")

# helper: writes Rmod code to a temporary file
write_rmod = function(txt, name) {
  rmod_file = file.path(path_tmp, paste0(name, ".Rmod"))
  writeLines(txt, rmod_file)
  return(rmod_file)
}

# helper: compiles, loads and calibrates a model in a new environment
calib_env = function(rmod_file, ...) {
  env = new.env()
  compileRmod(rmod_file, run = FALSE, use_cache = FALSE, verbose = FALSE, envir = env, ...)
  utils::capture.output(calib(envir = env, print_info = FALSE, verbose = "error_only"))
  return(env)
}

# Scalar calib-only parameters --------------------

rmod_scalar = function(target_def) c(
  "model:",
  "  GVA: GVA[tt] = pY[tt] * Y[tt]",
  "func:",
  "  @CESf(Y, K, L, sharename = alpha, scale = TFP)",
  "calib:",
  "  sigY       = 0.7",
  "  pK_target  = 0.1",
  "  pL_target  = 2.0",
  "  GVA_target = 100",
  "  incshareK  = 0.3",
  "  incshareL  = 1 - 0.3",
  paste("  K_target", target_def, "GVA_target * incshareK / pK_target"),
  paste("  L_target", target_def, "GVA_target * incshareL / pL_target"),
  "  @CESf_calib(Y, K, L, sharename = alpha, scale = TFP)",
  "  K0  = K_target",
  "  L0  = L_target",
  "  pY0 = 1.0",
  "  TFP0: GVA0 = 100"
)

env_interm = calib_env(write_rmod(rmod_scalar(":="), "calib_only_interm"))
env_param  = calib_env(write_rmod(rmod_scalar("="), "calib_only_param"))

expect_false(exists("K_target", envir = env_interm, inherits = FALSE))
expect_equal(env_param$K_target, 300)
expect_equal(env_param$L_target, 35)
expect_equal(env_param$GVA_target, 100)
expect_equal(env_param$alphaK, env_interm$alphaK)
expect_equal(env_param$alphaL, env_interm$alphaL)
expect_equal(env_param$TFP0, env_interm$TFP0)
expect_false(exists("K_target", envir = globalenv(), inherits = FALSE)) # no leakage into global environment

m = compileRmod(file.path(path_tmp, "calib_only_param.Rmod"), run = "no_load", use_cache = FALSE, verbose = FALSE)
expect_true(all(c("K_target", "L_target") %in% m$calib$unknowns))
expect_false(any(c("pK_target", "GVA_target") %in% m$calib$unknowns))

# Calib-only parameter names ending with 0 --------

rmod_zero = c(
  "model:",
  "  Y: Y[tt] = A[tt] * K[tt]",
  "calib:",
  "  base0 = 2",
  "  lvl0  = 3 * base0",
  "  K0    = lvl0",
  "  A0: Y0 = 12"
)

env_zero = calib_env(write_rmod(rmod_zero, "calib_only_zero"))
expect_equal(env_zero$lvl0, 6)
expect_equal(env_zero$A0, 2)

# Indexed calib-only parameters -------------------

rmod_md = c(
  "dim:",
  "  tt = 1:100",
  "  i  = 1:2",
  "model:",
  "  GVA: GVA[i,tt] = TFP[i,tt] * K[i,tt]^alpha[i] * L[i,tt]^(1-alpha[i]) | i = 1:2",
  "calib:",
  "  pK_target[i]  = 0.1 | i = 1:2",
  "  GVA_target[1] = 100",
  "  GVA_target[2] = 50",
  "  incshareK[i]  = 0.3 | i = 1:2",
  "  alpha[i]      = incshareK[i] | i = 1:2",
  "  K_target[i]   = GVA_target[i] * incshareK[i] / pK_target[i] | i = 1:2",
  "  K0[i]         = K_target[i] | i = 1:2",
  "  L0[i]         = 10 | i = 1:2",
  "  TFP0[i]: GVA0[i] = GVA_target[i] | i = 1:2"
)

file_md = write_rmod(rmod_md, "calib_only_md")
env_md  = calib_env(file_md)
expect_equal(env_md$K_target, c(300, 150))
expect_equal(env_md$pK_target, c(0.1, 0.1))
expect_equal(env_md$GVA_target, c(100, 50))
expect_equal(env_md$K0, c(300, 150))

# indexed value declarations only (no explicit calib-only declaration)
rmod_md_value = rmod_md[!grepl("^  (K_target|K0)\\[", rmod_md)] |> c("  K0[i] = GVA_target[i] * incshareK[i] / pK_target[i] | i = 1:2")
env_md_value  = calib_env(write_rmod(rmod_md_value, "calib_only_md_value"))
expect_equal(env_md_value$pK_target, c(0.1, 0.1))
expect_equal(env_md_value$K0, c(300, 150))

rmod_2d = c(
  "dim:",
  "  tt = 1:100",
  "  i  = 1:2",
  "  j  = 1:3",
  "model:",
  "  X: X[i,j,tt] = A[i,j,tt] * B[j] | i = 1:2 | j = 1:3",
  "calib:",
  "  share[i,j]  = 0.1 * i + 0.01 * j | i = 1:2 | j = 1:3",
  "  tot[j]      = 10 * j | j = 1:3",
  "  base        = 2",
  "  lvl[i,j]    = share[i,j] * tot[j] | i = 1:2 | j = 1:3",
  "  lvl2[i,j]   = base * lvl[i,j] | i = 1:2 | j = 1:3",
  "  B[j]        = 1 | j = 1:3",
  "  A0[i,j]: X0[i,j] = lvl2[i,j] | i = 1:2 | j = 1:3",
  "  unused_expl = base * 3",
  "  info[j]     = 5 * j | j = 1:3"
)

file_2d = write_rmod(rmod_2d, "calib_only_2d")
env_2d  = calib_env(file_2d)
lvl2_expected = 2 * outer(c(0.1, 0.2), c(0.01, 0.02, 0.03), "+") * matrix(c(10, 20, 30), 2, 3, byrow = TRUE)
expect_equal(env_2d$lvl2, lvl2_expected)
expect_equal(env_2d$A0, lvl2_expected)
expect_equal(dim(env_2d$lvl), c(2L, 3L))
expect_equal(env_2d$info, c(5, 10, 15)) # unused value declarations are exported
expect_false(exists("unused_expl", envir = env_2d, inherits = FALSE)) # unused explicit declarations are still dropped

# Intermediate terms are inserted before loop controls are applied --------

# unindexed intermediate term containing a loop index (as generated by @CESf_calib/@CDf_calib with ind)
rmod_interm_md = c(
  "dim:",
  "  tt = 1:100",
  "  j  = 1:2",
  "model:",
  "  GVA: GVA[j,tt] = pY[j,tt] * Y[j,tt]",
  "  pY:  pY[j,tt]  = pZ[j,tt] * Z_Y[j,tt]",
  "  Q:   pQ[j,tt]  = pZ[j,tt] * Z_Q[j,tt]",
  "func:",
  "  @CDf(Y, K, L, sharename = alpha, scale = TFP, ind = j)",
  "  @CESf(Z, Y, Q, sharename = z, ind = j)",
  "calib:",
  "  sigZ[j]       = 0.3",
  "  Y_target[1]   = 40",
  "  Y_target[2]   = 60",
  "  Q_target[1]   = 30",
  "  Q_target[2]   = 36",
  "  incshareY[j]  = Y_target[j] / (Y_target[j] + Q_target[j])",
  "  incshareQ[j]  = 1 - incshareY[j]",
  "  incshareK[1]  = 0.3",
  "  incshareK[2]  = 0.4",
  "  incshareL[j]  = 0.5 * (1 - incshareK[j])", # does not sum to one with incshareK
  "  @CDf_calib(Y, K, L, sharename = alpha, scale = TFP, ind = j)",
  "  @CESf_calib(Z, Y, Q, sharename = z, ind = j)",
  "  K0[j]  = 10",
  "  L0[j]  = 10",
  "  pZ0[j] = 1",
  "  pQ0[j] = 1",
  "  TFP0[j]: pY0[j] * Y0[j] = Y_target[j]"
)

env_interm_md = calib_env(write_rmod(rmod_interm_md, "calib_interm_md"))
expect_equal(env_interm_md$zY + env_interm_md$zQ, c(1, 1))
expect_equal(env_interm_md$zY, c(40 / 70, 60 / 96))
expect_equal(env_interm_md$alphaK + env_interm_md$alphaL, c(1, 1))
expect_equal(env_interm_md$alphaK, c(0.3 / 0.65, 0.4 / 0.7))
expect_equal(env_interm_md$pY0, c(1, 1))

# indexed intermediate terms (exact match) and unindexed ones with loop index in definition
rmod_interm_ind = c(
  "dim:",
  "  tt = 1:100",
  "  j  = 1:2",
  "model:",
  "  Y: Y[j,tt] = A[j,tt] * K[j]",
  "calib:",
  "  x[1] = 2",
  "  x[2] = 3",
  "  K[j] = 1",
  "  tmp1[j] := 10 * x[j]",
  "  tmp2    := tmp1[j] + x[j]",
  "  A0[j]: Y0[j] = tmp2"
)

env_interm_ind = calib_env(write_rmod(rmod_interm_ind, "calib_interm_ind"))
expect_equal(env_interm_ind$A0, c(22, 33))

# Errors ------------------------------------------

# undefined index in calib-only parameter
rmod_md_undef = sub("pK_target[i]  = 0.1 | i = 1:2", "pK_target[q]  = 0.1 | q = 1:2", rmod_md, fixed = TRUE)
expect_error(compileRmod(write_rmod(rmod_md_undef, "calib_only_undef"), run = "no_load", use_cache = FALSE, verbose = FALSE), class = "logic_error")

# masked/blocked calib-only parameter names
rmod_masked = gsub("K_target", "gamma", rmod_scalar("="), fixed = TRUE)
file_masked = write_rmod(rmod_masked, "calib_only_masked")
expect_error(compileRmod(file_masked, run = "no_load", use_cache = FALSE, verbose = FALSE), class = "grammar_error")
expect_message(compileRmod(file_masked, run = "no_load", use_cache = FALSE, verbose = FALSE, block_masked = FALSE), "masked")

# loop controls in intermediate terms
rmod_interm_loop = sub("tmp1[j] := 10 * x[j]", "tmp1[j] := 10 * x[j] | j = 1:2", rmod_interm_ind, fixed = TRUE)
expect_error(compileRmod(write_rmod(rmod_interm_loop, "calib_interm_loop"), run = "no_load", use_cache = FALSE, verbose = FALSE), class = "grammar_error")

# duplicate intermediate terms (calib and model block)
rmod_interm_dupl = c(rmod_interm_ind, "  tmp2 := 1")
expect_error(compileRmod(write_rmod(rmod_interm_dupl, "calib_interm_dupl"), run = "no_load", use_cache = FALSE, verbose = FALSE), class = "grammar_error")
rmod_interm_dupl_model = append(rmod_interm_ind, c("  tmpm := K[j]", "  tmpm := 2"), after = 4)
expect_error(compileRmod(write_rmod(rmod_interm_dupl_model, "model_interm_dupl"), run = "no_load", use_cache = FALSE, verbose = FALSE), class = "grammar_error")

# Writing to scripts ------------------------------

expect_silent(test_Rmod2script(write_rmod(c(rmod_md, "run:", "  calib()"), "calib_only_md_run")))
expect_silent(test_Rmod2script(write_rmod(c(rmod_2d, "run:", "  calib()", "  stopifnot(all.equal(lvl2[2, 3], 13.8))"), "calib_only_2d_run"), standalone = TRUE))

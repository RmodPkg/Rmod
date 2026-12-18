# Test: calibration of demand CES splits over indexed inputs (@CESd/@CESd_calib, @CDd/@CDd_calib)

source("helper.R", local = TRUE)

if (!at_home() && Sys.getenv("R_COVR") != "true") exit_file("Skipping long-running tests on CRAN!")

rmod_cesd = c(
  "dim:",
  "  tt = 1:10",
  "  i  = 1:2",
  "  j  = 1:3",
  "model:",
  "  @CESd(X, x, ind = j)",
  "  @CESd(Z, z, ind = i, j, ind_aggr = i, sharename = a)",
  "  @CDd(V, v, ind = i, j)",
  "  S|predet: S[tt+1] = (1 - delta) * S[tt] + X[tt]", # dynamic model (a static C++ model breaks later dynamic C++ compilations in the same session)
  "calib:",
  "  delta     = 0.1",
  "  sigX      = 0.7",
  "  X0        = 10",
  "  px0[j]    = 0.5 * j",
  "  xshare[1] = 0.2",
  "  xshare[2] = 0.3",
  "  xshare[3] = 0.5",
  "  @CESd_calib(X, x, ind = j)",
  "  sigZ[1]   = 1.0",
  "  sigZ[2]   = 1.5",
  "  Z0[i]     = 5 * i",
  "  pz0[i,j]  = 0.2 * i + 0.3 * j",
  "  w[i,j]    = i + j",
  "  @CESd_calib(Z, z <- w[i,j], ind = i, j, ind_aggr = i, sharename = a)",
  "  V0        = 2",
  "  pv0[i,j]  = 1 + 0.1 * i * j",
  "  @CDd_calib(V, v <- 1.0, ind = i, j)"
)

# C++ compilation clears tempdir(), hence use separate temporary directory
path_macrofunc = paste0(path_tmp, "_macrofunc")
dir.create(path_macrofunc, showWarnings = FALSE)

rmod_file = file.path(path_macrofunc, "macrofunc_cesd.Rmod")
writeLines(rmod_cesd, rmod_file)

for (cpp in c(FALSE, TRUE)) {
  env = new.env()
  compileRmod(rmod_file, run = FALSE, cpp = cpp, use_cache = FALSE, verbose = FALSE, envir = env)
  utils::capture.output(calib(envir = env, print_info = FALSE, verbose = "error_only"))

  # calibrated expenditure shares hit their targets
  expect_equal(as.vector(env$px0 * env$x0 / (env$pX0 * env$X0)), c(0.2, 0.3, 0.5))
  expect_equal(env$pz0 * env$z0 / as.vector(env$pZ0 * env$Z0), env$w / rowSums(env$w))
  expect_equal(as.vector(env$pv0 * env$v0 / (env$pV0 * env$V0)), rep(1 / 6, 6))
}

unlink(path_macrofunc, recursive = TRUE)

# Test: Blanchard-Kahn check (checkBK) with lag/lead expansion

source("helper.R", local = TRUE)

if (!at_home() && Sys.getenv("R_COVR") != "true") exit_file("Skipping long-running tests on CRAN!")

# Basic tests ------------------------------

# C++ compilation (in other test files) clears tempdir(), hence use separate temporary directory
path_bk = paste0(path_tmp, "_checkBK")
dir.create(path_bk, showWarnings = FALSE)

# compiles and runs (calib) a model and returns the eigenvalues computed by checkBK()
bk_eigval = function(model) {
  file = file.path(path_bk, "bk.Rmod")
  writeLines(model, file)
  env = new.env()
  out = NULL
  invisible(capture.output({
    compileRmod(file, envir = env, verbose = FALSE)
    out = Rmod:::checkBK(env[["Rmodctrl"]], FALSE, envir = env)
  }))
  return(out)
}

# |roots| of polynomial with increasing order coefficients
abs_roots = function(coefs) sort(Mod(polyroot(coefs)), decreasing = TRUE)

# leads > tt + 1 without lags: x[tt] = a*x[tt+1] + b*x[tt+2] + z
model_lead = r"{
dim:
  tt = 1:200
model:
  x: x[tt] = 0.5*x[tt+1] + 0.3*x[tt+2] + 1
run:
  calib()
}"

model_lead_manual = r"{
dim:
  tt = 1:200
model:
  x: x[tt] = 0.5*xl[tt] + 0.3*xl[tt+1] + 1
  xl: xl[tt] = x[tt+1]
run:
  calib()
}"

eig_lead = bk_eigval(model_lead)
expect_equal(eig_lead, bk_eigval(model_lead_manual))
expect_equal(eig_lead, abs_roots(c(-1, 0.5, 0.3)))

# leads > tt + 1 with lags
model_leadlag = r"{
dim:
  tt = 1:300
model:
  x: x[tt] = 0.4*x[tt+1] + 0.2*x[tt+3] + 0.1*x[tt-2] + 0.1*y[tt-1] + 1
  y: y[tt] = 0.5*y[tt-1] + 0.2*x[tt+2]
run:
  calib()
}"

model_leadlag_manual = r"{
dim:
  tt = 1:300
model:
  x: x[tt] = 0.4*xl1[tt] + 0.2*xl2[tt+1] + 0.1*xg[tt-1] + 0.1*y[tt-1] + 1
  xl1: xl1[tt] = x[tt+1]
  xl2: xl2[tt] = xl1[tt+1]
  xg: xg[tt] = x[tt-1]
  y: y[tt] = 0.5*y[tt-1] + 0.2*xl1[tt+1]
run:
  calib()
}"

expect_equal(bk_eigval(model_leadlag), bk_eigval(model_leadlag_manual))

# lead > tt + 1 of a predetermined variable
model_predet = r"{
dim:
  tt = 1:300
model:
  K|predet: K[tt+1] = (1-d)*K[tt] + Inv[tt]
  Inv: Inv[tt] = 0.5*Inv[tt+1] + 0.02*(Kbar - K[tt+2]) + 0.5*Invbar
calib:
  d = 0.1
  Kbar = 10
  Invbar = 1
run:
  calib()
}"

model_predet_manual = r"{
dim:
  tt = 1:300
model:
  K|predet: K[tt+1] = (1-d)*K[tt] + Inv[tt]
  Kl: Kl[tt] = K[tt+1]
  Inv: Inv[tt] = 0.5*Inv[tt+1] + 0.02*(Kbar - Kl[tt+1]) + 0.5*Invbar
calib:
  d = 0.1
  Kbar = 10
  Invbar = 1
run:
  calib()
}"

expect_equal(bk_eigval(model_predet), bk_eigval(model_predet_manual))

# lags < tt - 2: x[tt] = 0.5*x[tt+1] + 0.1*x[tt-1] + 0.05*x[tt-3] + 1
model_lag = r"{
dim:
  tt = 1:300
model:
  x: x[tt] = 0.5*x[tt+1] + 0.1*x[tt-1] + 0.05*x[tt-3] + 1
run:
  calib()
}"

model_lag_manual = r"{
dim:
  tt = 1:300
model:
  x: x[tt] = 0.5*x[tt+1] + 0.1*x[tt-1] + 0.05*x2[tt-1] + 1
  x1: x1[tt] = x[tt-1]
  x2: x2[tt] = x1[tt-1]
run:
  calib()
}"

eig_lag = bk_eigval(model_lag)
expect_equal(eig_lag, bk_eigval(model_lag_manual))
expect_equal(eig_lag, abs_roots(c(0.05, 0, 0.1, -1, 0.5)))

# several variables with lags < tt - 2
model_lags = r"{
dim:
  tt = 1:300
model:
  x: x[tt] = 0.5*x[tt+1] + 0.1*x[tt-1] + 0.03*x[tt-3] + 0.02*x[tt-4] + 0.1*y[tt-2] + 1
  y: y[tt] = 0.4*y[tt-1] + 0.1*x[tt-3]
run:
  calib()
}"

model_lags_manual = r"{
dim:
  tt = 1:300
model:
  x: x[tt] = 0.5*x[tt+1] + 0.1*x[tt-1] + 0.03*x2[tt-1] + 0.02*x3[tt-1] + 0.1*y1[tt-1] + 1
  y: y[tt] = 0.4*y[tt-1] + 0.1*x2[tt-1]
  x1: x1[tt] = x[tt-1]
  x2: x2[tt] = x1[tt-1]
  x3: x3[tt] = x2[tt-1]
  y1: y1[tt] = y[tt-1]
run:
  calib()
}"

expect_equal(bk_eigval(model_lags), bk_eigval(model_lags_manual))

# linsys() at arbitrary values ------------------------------

# y[tt] = 0.5*y[tt+1]^2 + 0.2*y[tt-1] + s[tt] with static s[tt] = 0.3*y[tt]^2
# linearized around y0: y0*y[tt+1] + 0.2*y[tt-1] - (1 - 0.6*y0)*y[tt] = 0 and s[tt] = 0.6*y0*y[tt]
model_linsys = r"{
dim:
  tt = 1:100
model:
  y: y[tt] = 0.5*y[tt+1]^2 + 0.2*y[tt-1] + s[tt]
  s: s[tt] = 0.3*y[tt]^2
}"

file_linsys = file.path(path_bk, "linsys.Rmod")
writeLines(model_linsys, file_linsys)
env_linsys = new.env()
invisible(capture.output(compileRmod(file_linsys, run = FALSE, envir = env_linsys, verbose = FALSE)))

ctrl  = env_linsys[["Rmodctrl"]]
lin   = ctrl[["dynsolve"]][["lin"]]
vars  = ctrl[["dyncollect"]][["vars"]]
i_y   = match("y", vars)
i_s   = match("s", vars)

expect_true(lin[["paired"]])
expect_equal(lin[["col_var"]][lin[["col_static"]]], i_s)
expect_equal(lin[["col_var"]][lin[["col_t"]]], lin[["col_var"]][lin[["col_t1"]]])

for (y0 in c(0.5, 2)) {
  x = numeric(length(vars)); x[i_y] = y0; x[i_s] = 0.3 * y0^2
  sys = Rmod:::linsys(ctrl, x, envir = env_linsys)
  eig = sort(Mod(geigen::geigen(-sys[["J1"]], sys[["J2"]], FALSE, TRUE)$values), decreasing = TRUE)
  expect_equal(eig, abs_roots(c(0.2, -(1 - 0.6 * y0), y0)))

  # static recovery holds for any (z[tt], z[tt+1]) solving the reduced system: s[tt] = 0.6*y0*y[tt]
  is_y = (lin[["col_var"]][lin[["col_t"]]] == i_y) & (lin[["col_shift"]][lin[["col_t"]]] == 0)
  JJ   = cbind(sys[["J1"]], sys[["J2"]])
  nt   = ncol(sys[["J1"]])
  sv   = svd(JJ, nv = ncol(JJ))
  null = sv$v[, (sum(sv$d > 1e-10) + 1):ncol(JJ), drop = FALSE]
  for (k in seq_len(ncol(null))) {
    z_t  = null[seq_len(nt), k]
    z_t1 = null[nt + seq_len(nt), k]
    expect_equal(drop(sys[["static_t"]] %*% z_t + sys[["static_t1"]] %*% z_t1), 0.6 * y0 * z_t[is_y])
  }
}

# Rmodctrl survives writing to file
lst = local({eval(parse(text = Rmod:::list2file(env_linsys$Rmodctrl))); Rmodctrl})
expect_identical(lst[["dynsolve"]][["lin"]], lin)

empty = list(int = integer(0), dbl = numeric(0), lgl = logical(0), chr = character(0))
tmp   = list(empty = empty)
expect_identical(local({eval(parse(text = Rmod:::list2file(tmp$empty))); empty}), empty)

# Rmodctrl without linearization info
ctrl_old = ctrl
ctrl_old$dynsolve$lin = NULL
x = numeric(length(vars)); x[i_y] = 0.5; x[i_s] = 0.075
expect_error(Rmod:::linsys(ctrl_old, x, envir = env_linsys), "No information on the linearized system")

# structure of the linearized system (genlinstruct) ------------------------------

# compiles a model and returns the structure of the linearized system (with debug names)
bk_lin = function(model) {
  file = file.path(path_bk, "bk_lin.Rmod")
  writeLines(model, file)
  env = new.env()
  invisible(capture.output(compileRmod(file, run = FALSE, envir = env, verbose = FALSE)))
  return(Rmod:::genlinstruct(env[["Rmodctrl"]], add_names = TRUE))
}

# columns ordered by time, shift and variable
is_ordered = function(lin) {
  col_time = integer(lin[["n_col"]]); col_time[lin[["col_t1"]]] = 1L
  return(!is.unsorted((col_time * 1000 + lin[["col_shift"]] + 500) * 1000 + lin[["col_var"]], strictly = TRUE))
}

lin_linsys = bk_lin(model_linsys)
expect_identical(lin_linsys[["col_names"]], c("y@lag@1[tt]", "s[tt]", "y[tt]", "y@lag@1[tt + 1]", "y[tt + 1]"))
expect_identical(lin_linsys[["row_names"]], c("eq_1", "eq_2", "aux_1"))
expect_identical(lin_linsys[["col_names"]][lin_linsys[["col_static"]]], "s[tt]")
expect_identical(lin_linsys[!(names(lin_linsys) %in% c("col_names", "row_names"))], lin)
expect_true(is_ordered(lin_linsys))
expect_true(is_ordered(bk_lin(model_lead_manual))) # no lag/lead expansion
expect_true(is_ordered(bk_lin(model_predet)))

# multidimensional variable with lags and leads > tt + 1
model_multi = r"{
dim:
  tt = 1:300
  j  = 1:2
model:
  x: x[j,tt] = 0.4*x[j,tt+1] + 0.2*x[j,tt+2] + 0.1*x[j,tt-2] + 0.05*y[tt-1] + 1 | j = 1:2
  y: y[tt] = 0.5*y[tt-1] + 0.1*x[1,tt+1]
run:
  calib()
}"

model_multi_manual = r"{
dim:
  tt = 1:300
  j  = 1:2
model:
  x: x[j,tt] = 0.4*xl[j,tt] + 0.2*xl[j,tt+1] + 0.1*xg[j,tt-1] + 0.05*y[tt-1] + 1 | j = 1:2
  xl: xl[j,tt] = x[j,tt+1] | j = 1:2
  xg: xg[j,tt] = x[j,tt-1] | j = 1:2
  y: y[tt] = 0.5*y[tt-1] + 0.1*xl[1,tt]
run:
  calib()
}"

expect_equal(bk_eigval(model_multi), bk_eigval(model_multi_manual))
lin_multi = bk_lin(model_multi)
expect_true(is_ordered(lin_multi))
expect_true(lin_multi[["paired"]])
expect_true(all(c("x[1]@lag@2[tt]", "x[2]@lead@1[tt + 1]", "x[1, tt + 1]", "y@lag@1[tt]") %in% lin_multi[["col_names"]]))

# predetermined variable (only lead 1) combined with leads > tt + 1 of another variable
model_predet_lead = r"{
dim:
  tt = 1:300
model:
  K|predet: K[tt+1] = 0.9*K[tt] + Inv[tt]
  Inv: Inv[tt] = 0.3*Inv[tt+1] + 0.2*Inv[tt+3] + 0.01*(10 - K[tt]) + 0.5
run:
  calib()
}"

model_predet_lead_manual = r"{
dim:
  tt = 1:300
model:
  K|predet: K[tt+1] = 0.9*K[tt] + Inv[tt]
  Inv: Inv[tt] = 0.3*Il1[tt] + 0.2*Il2[tt+1] + 0.01*(10 - K[tt]) + 0.5
  Il1: Il1[tt] = Inv[tt+1]
  Il2: Il2[tt] = Il1[tt+1]
run:
  calib()
}"

expect_equal(bk_eigval(model_predet_lead), bk_eigval(model_predet_lead_manual))
expect_true(is_ordered(bk_lin(model_predet_lead)))

unlink(path_bk, recursive = TRUE)

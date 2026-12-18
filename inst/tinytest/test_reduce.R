# Test: reduce functions (sum_i, prod_i, mean_i, count_i)

source("helper.R", local = TRUE)

# CRAN-only tests --------------------------

dim = data.frame(name = c("i", "j", "k", "tt"), value = c(2L, 3L, 2L, 300L))
xr  = function(string) as.character(Rmod:::expand_reduce_(string, dim))

# explicit ranges
expect_identical(xr("sum_i(X[k, j, tt], k = 1:2)"), "(X[1, j, tt] + X[2, j, tt])")
expect_identical(xr("prod_i(a[i, tt] + b[i], i = 1:2)"), "((a[1, tt] + b[1]) * (a[2, tt] + b[2]))")
expect_identical(xr("sum_i(X[k, j, tt]^sig[i], k = 1:2, j = 1:2)"),
                 "((X[1, 1, tt]^sig[i]) + (X[2, 1, tt]^sig[i]) + (X[1, 2, tt]^sig[i]) + (X[2, 2, tt]^sig[i]))")
expect_identical(xr("sum_i(X[k + 1, tt], k = c(1, 3))"), "(X[2, tt] + X[4, tt])")

# implicit ranges from dim information (first index varies fastest)
expect_identical(xr("sum_i(X[k, j, tt], k, j)"), "(X[1, 1, tt] + X[2, 1, tt] + X[1, 2, tt] + X[2, 2, tt] + X[1, 3, tt] + X[2, 3, tt])")
expect_identical(xr("sum_i(X[k, j, tt], k, j = 2:3)"), "(X[1, 2, tt] + X[2, 2, tt] + X[1, 3, tt] + X[2, 3, tt])")

# mean_i and count_i
expect_identical(xr("mean_i(X[k, tt], k)"), "((X[1, tt] + X[2, tt]) / 2)")
expect_identical(xr("count_i(j = 1:3, i = 1:2)"), "6")
expect_identical(xr("count_i(j)"), "3")
expect_identical(xr("prod_i(X[k, tt], k)^(1/count_i(k))"), "(X[1, tt] * X[2, tt])^(1/2)")

# nested reduce functions (outer first, i.e. inner ranges may depend on outer indices)
expect_identical(xr("sum_i(sum_i(x[k, l, tt], l = 1:k), k = 1:3)"),
                 "((x[1, 1, tt]) + (x[2, 1, tt] + x[2, 2, tt]) + (x[3, 1, tt] + x[3, 2, tt] + x[3, 3, tt]))")
expect_identical(xr("sum_i(y[k, tt] / count_i(l = 1:k), k = 1:2)"), "((y[1, tt]/1) + (y[2, tt]/2))")

# leads and lags, index values in expressions
expect_identical(xr("sum_i(beta^s * C[tt + s], s = -1:1)"), "((beta^-1 * C[tt - 1]) + (beta^0 * C[tt]) + (beta^1 * C[tt + 1]))")

# free (outer) indices of the same name are not affected (lexical scoping)
expect_identical(xr("Y[k, tt] / sum_i(Y[k, tt], k)"), "Y[k, tt] / (Y[1, tt] + Y[2, tt])")

# terms are put in brackets if necessary
expect_identical(xr("sum_i(if (a > 0) x[k] else y[k], k)"), "((if (a > 0) x[1] else y[1]) + (if (a > 0) x[2] else y[2]))")
expect_identical(xr("sum_i(-x[k], k)"), "((-x[1]) + (-x[2]))")

# unused index: expanded anyway and info returned
tmp = Rmod:::expand_reduce_("sum_i(alpha, j = 1:3)", dim)
expect_identical(as.character(tmp), "(alpha + alpha + alpha)")
expect_identical(length(attr(tmp, "info")), 1L)
expect_identical(length(attr(Rmod:::expand_reduce_("count_i(j)", dim), "info")), 0L)

# no reduce function
expect_identical(xr("X[j, tt] + sum(x)"), "X[j, tt] + sum(x)")
expect_identical(Rmod:::expand_reduce(NULL, dim, block = "model"), NULL)

# reduce_argpos
expect_equal(Rmod:::reduce_argpos("count_i(x[k],k)", "x[k]"), c(9, 12))
expect_equal(Rmod:::reduce_argpos("sum_i(Y[k,tt],k)", "k"), c(15, 15))
expect_equal(Rmod:::reduce_argpos("sum_i(Y[k,tt],k)", NULL), c(1, 16))

# user errors
xr_err = function(string) {
  Rmod:::expand_reduce(string, dim, orig_info = list(list(string), "[test]"), block = "model", verbose = FALSE)
}

expect_error(xr_err("X[tt] = count_i(x[k], k)"), class = "grammar_error")        # body in count_i
expect_error(xr_err("X[tt] = sum_i(x[k], q)"), class = "logic_error")            # undefined index
expect_error(xr_err("X[tt] = sum_i(x[k], k = 1:n)"), class = "syntax_error")     # range not evaluable
expect_error(xr_err("X[tt] = sum_i(x[k], k = c(1.5, 2))"), class = "syntax_error") # non-integer range
expect_error(xr_err("X[tt] = sum_i(x[k], k = 1:pi)"), class = "syntax_error")    # no symbols in ranges
expect_error(xr_err("X[tt] = sum_i(x[tt], tt)"), class = "grammar_error")        # time index
expect_error(xr_err("X[tt] = sum_i(x[K], K = 1:2)"), class = "grammar_error")    # invalid index name
expect_error(xr_err("X[tt] = sum_i(x[k], k, k = 1:2)"), class = "grammar_error") # duplicate index
expect_error(xr_err("X[tt] = sum_i(x[k], x[k])"), class = "grammar_error")       # invalid index argument
expect_error(xr_err("X[tt] = sum_i(sum_i(x[k], k), k)"), class = "grammar_error") # nested re-use of index
expect_error(xr_err("X[tt] = sum_i(x[1])"), class = "syntax_error")              # no index
expect_error(xr_err("X[tt] = sum_i(k = 1:2)"), class = "syntax_error")           # no body
expect_error(Rmod:::reduce_check_func("f = function(x) sum_i(x, j)", list(list("f = function(x) sum_i(x, j)"), "[test]")), class = "grammar_error")

if (!at_home() && Sys.getenv("R_COVR") != "true") exit_file("Skipping long-running tests on CRAN!")

# Basic tests ------------------------------

model_reduce = r"{
dim:

  tt = 1:100
  j  = 1:2
  k  = 1:3

model:

  K|predet: K[j,k,tt+1] = Inv[j,tt] + (1-delta[j])*K[j,k,tt]
  S: S[k,tt] = sum_i(K[j,k,tt], j)
  P: P[tt]   = prod_i(K[j,k,tt]^w[k], j, k = 1:3)
  Avg: Avg[tt] = mean_i(S[k,tt], k)
  G: G[tt]   = prod_i(S[k,tt], k)^(1/count_i(k))
  H: H[j,tt] = K[j,1,tt] / sum_i(K[j,k,tt], k)
  Tri: Tri[tt] = sum_i(sum_i(K[j,l,tt], l = 1:j), j = 1:2)

calib:

  delta[1] = 0.03
  delta[2] = 0.035
  Inv0[j]  = 0.4
  w[k]     = 1 / count_i(k)

startguess:

  K0[j,k] = 10 + sum_i(1.0 * l, l = 1:3)

run:

  calib()
}"

# C++ compilation clears tempdir(), hence use separate temporary directory
path_reduce = paste0(path_tmp, "_reduce")
dir.create(path_reduce, showWarnings = FALSE)

file_reduce = file.path(path_reduce, "reduce.Rmod")
writeLines(model_reduce, file_reduce)

for (cpp in c(FALSE, TRUE)) {
  for (deriv_type in c("Deriv", "AD")) {
    expect_silent(compileRmod(file_reduce, cpp = cpp, deriv_type = deriv_type, verbose = FALSE))
    expect_equal(as.vector(S0), colSums(K0))
    expect_equal(as.vector(P0), prod(K0^matrix(w, 2, 3, byrow = TRUE)))
    expect_equal(as.vector(Avg0), mean(colSums(K0)))
    expect_equal(as.vector(G0), prod(colSums(K0))^(1/3))
    expect_equal(as.vector(H0), K0[, 1] / rowSums(K0))
    expect_equal(as.vector(Tri0), K0[1, 1] + K0[2, 1] + K0[2, 2])
  }
}

# same model with hand-expanded reduce functions gives same results
model_manual = model_reduce |>
  sub(pattern = "sum_i(K[j,k,tt], j)", replacement = "K[1,k,tt] + K[2,k,tt]", fixed = TRUE) |>
  sub(pattern = "prod_i(K[j,k,tt]^w[k], j, k = 1:3)",
      replacement = "K[1,1,tt]^w[1] * K[2,1,tt]^w[1] * K[1,2,tt]^w[2] * K[2,2,tt]^w[2] * K[1,3,tt]^w[3] * K[2,3,tt]^w[3]", fixed = TRUE) |>
  sub(pattern = "mean_i(S[k,tt], k)", replacement = "(S[1,tt] + S[2,tt] + S[3,tt]) / 3", fixed = TRUE) |>
  sub(pattern = "prod_i(S[k,tt], k)^(1/count_i(k))", replacement = "(S[1,tt] * S[2,tt] * S[3,tt])^(1/3)", fixed = TRUE) |>
  sub(pattern = "sum_i(K[j,k,tt], k)", replacement = "(K[j,1,tt] + K[j,2,tt] + K[j,3,tt])", fixed = TRUE) |>
  sub(pattern = "sum_i(sum_i(K[j,l,tt], l = 1:j), j = 1:2)", replacement = "K[1,1,tt] + K[2,1,tt] + K[2,2,tt]", fixed = TRUE) |>
  sub(pattern = "1 / count_i(k)", replacement = "1 / 3", fixed = TRUE) |>
  sub(pattern = "10 + sum_i(1.0 * l, l = 1:3)", replacement = "16", fixed = TRUE)

expect_false(grepl("_i(", model_manual, fixed = TRUE))

file_manual = file.path(path_reduce, "reduce_manual.Rmod")
writeLines(model_manual, file_manual)

expect_silent(compileRmod(file_reduce, verbose = FALSE))
res_reduce = list(K0, S0, P0, Avg0, G0, H0, Tri0)
expect_silent(compileRmod(file_manual, verbose = FALSE))
res_manual = list(K0, S0, P0, Avg0, G0, H0, Tri0)
expect_equal(res_reduce, res_manual)

# reduced indices are excluded from default loop controls
tmp_obj = compileRmod(file_reduce, run = "no_load", verbose = FALSE)
expect_identical(tmp_obj$model$loopctrl[[2]]$name, "k")          # S[k, tt]: j is reduced
expect_identical(tmp_obj$model$loopctrl[[6]]$name, "j")          # H[j, tt]: k is reduced
expect_true(all(is.na(tmp_obj$model$loopctrl[[3]])))             # P[tt]: j and k are reduced

# info message for unused indices
model_info = sub("sum_i(K[j,k,tt], j)", "sum_i(K[1,k,tt], j)", model_reduce, fixed = TRUE)
file_info  = file.path(path_reduce, "reduce_info.Rmod")
writeLines(model_info, file_info)
expect_message(compileRmod(file_info, run = "no_load"), pattern = "does not occur in the body")

# compilation errors
model_error = sub("sum_i(K[j,k,tt], j)", "count_i(K[j,k,tt], j)", model_reduce, fixed = TRUE)
file_error  = file.path(path_reduce, "reduce_error.Rmod")
writeLines(model_error, file_error)
expect_error(compileRmod(file_error, run = "no_load", verbose = FALSE), class = "grammar_error")

unlink(path_reduce, recursive = TRUE)

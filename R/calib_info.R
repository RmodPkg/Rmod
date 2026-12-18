# ++++++++++++++++++++++++++++++ info functions ++++++++++++++++++++++++++++++ #
# put calib info functions here

# print_info
fprintinfo = function(myRmodctrl, width = getOption("width")) {

  if (!myRmodctrl$is_dynamic) return(invisible(0))

  nlag    = myRmodctrl$dynsolve$nlag
  nlead   = myRmodctrl$dynsolve$nlead
  npredet = myRmodctrl$dynsolve$npredet
  vars    = myRmodctrl$dyncollect$vars
  nvars   = length(vars) # = nendo [do not confuse with nvar]
  pvars   = if (npredet > 0) myRmodctrl$dyncollect$vars[1:npredet] else character(0)
  npvars  = if (npredet < length(vars)) myRmodctrl$dyncollect$vars[(1 + npredet):nvars] else character(0)
  if (length(myRmodctrl$dynsolve$ind_zero) > 0) {
    ind_nz = myRmodctrl$dynsolve$ind[-myRmodctrl$dynsolve$ind_zero]
  } else {
    ind_nz = myRmodctrl$dynsolve$ind
  }

  vars_full = rep(vars, 1 + nlag + nlead)

  lvars  = if (any(ind_nz < (1 - npredet))) vars_full[ind_nz[ind_nz < (1 - npredet)] + nlag * nvars + npredet] else character(0)
  leads  = if (any(ind_nz > (0 - npredet + nvars))) vars_full[ind_nz[ind_nz > (0 - npredet + nvars)] + nlag * nvars + npredet] else character(0)

  lvars  = setdiff(lvars, pvars)
  leads  = setdiff(leads, pvars)

  cat(strrep("=", width - 1), "\n\n", sep = "")
  cat("Model information:\n")

  cat(blanks("    No. endogenous variables:", 35), formatC(myRmodctrl$dynsolve$nendo, format = "d", digits = 0, width = 4), sep = "")
  if (length(vars) > 0) {
    cat("  =>  ", onlyshowfirst(vars, width - 35 - 8), "\n", sep = "")
  } else cat("\n")

  cat(blanks("    - of which predetermined:", 35), formatC(myRmodctrl$dynsolve$npredet, format = "d", digits = 0, width = 4), sep = "")
  if (length(pvars) > 0) {
    cat("  =>  ", onlyshowfirst(pvars, width - 35 - 8), "\n", sep = "")
  } else cat("\n")

  cat(blanks("    - of which non-predetermined:", 35), formatC(myRmodctrl$dynsolve$nendo - myRmodctrl$dynsolve$npredet, format = "d", digits = 0, width = 4), sep = "")
  if (length(npvars) > 0) {
    cat("  =>  ", onlyshowfirst(npvars, width - 35 - 8), "\n", sep = "")
  } else cat("\n")

  cat(blanks("        - of which with lags:", 35), formatC(length(lvars), format = "d", digits = 0, width = 4), sep = "")
  if (length(lvars) > 0) {
    cat("  =>  ", onlyshowfirst(lvars, width - 35 - 8), "\n", sep = "")
  } else cat("\n")

  cat(blanks("        - of which forward-looking:", 35), formatC(length(leads), format = "d", digits = 0, width = 4), sep = "")
  if (length(leads) > 0) {
    cat("  =>  ", onlyshowfirst(leads, width - 35 - 8), "\n", sep = "")
  } else cat("\n")

  return(invisible(list(endo = vars, endo_predet = pvars, endo_nonpredet = npvars, endo_nonpredet_lags = lvars, endo_nonpredet_forward = leads)))
}

# analyze the structure of the linearized dynamic system (once at compile time)
# each column of the (lag/lead expanded) first-order system is identified by (variable, shift, time):
#   variable: position in dyncollect$vars, time: 0 (tt) or 1 (tt + 1)
#   shift: 0 for the variable itself, -k for the lag helper x@lag@k, +j for the lead helper x@lead@j
# columns are ordered by time, shift and variable; rows are the model equations followed by auxiliary equations for the helpers
# the result is a set of integer index maps which linsys() applies to the Jacobian of dyn_func evaluated at arbitrary values
# add_names = TRUE adds column and row names (only for debugging, not stored in Rmodctrl)
genlinstruct = function(myRmodctrl, add_names = FALSE) {

  vars     = myRmodctrl$dyncollect$vars
  nvars    = length(vars)
  npredet  = myRmodctrl$dynsolve$npredet
  nlag     = myRmodctrl$dynsolve$nlag
  nlead    = myRmodctrl$dynsolve$nlead
  indo     = myRmodctrl$dynsolve$ind
  nzpos    = myRmodctrl$dynsolve$nzpos
  ind_zero = myRmodctrl$dynsolve$ind_zero

  neq         = nvars
  nshift      = nlag + nlead + 1
  npredet_ind = if (npredet > 0) (1 - 1:npredet) + nvars else integer(0)
  ind         = if (length(ind_zero) > 0) indo[-ind_zero] else indo

  # column key (ascending keys give the column order)
  colkey = function(v, shift, time) (time * nshift + shift + nlag) * nvars + v

  # Jacobian entries: equation, column in dyn_func's Jacobian and position in dyn_func's Jacobian output (sparse: vector, dense: matrix)
  if (length(nzpos) > 0) {
    if (!is.matrix(nzpos)) nzpos = matrix(nzpos, ncol = 2)
    jac_eq  = nzpos[, 1]
    jac_c   = nzpos[, 2]
  } else {
    jac_eq  = rep(seq_len(nvars), length(indo))
    jac_c   = rep(seq_along(indo), each = nvars)
  }
  jac_src = seq_along(jac_eq)
  jac_keep = !(jac_c %in% ind_zero)
  jac_eq  = jac_eq[jac_keep]; jac_c = jac_c[jac_keep]; jac_src = jac_src[jac_keep]

  # variable and time offset (-nlag, ..., nlead) of each Jacobian entry, helpers for lags and leads > 1
  jac_pos   = indo[jac_c] + npredet + nvars * nlag
  jac_v     = (jac_pos - 1) %% nvars + 1
  jac_b     = (jac_pos - 1) %/% nvars - nlag
  jac_time  = as.integer(jac_b >= 1)
  jac_key   = colkey(jac_v, jac_b - jac_time, jac_time)

  # maximum lag and lead of each variable
  ind_pos   = ind + npredet + nvars * nlag
  ind_v     = (ind_pos - 1) %% nvars + 1
  ind_b     = (ind_pos - 1) %/% nvars - nlag
  maxlag    = vapply(seq_len(nvars), function(v) max(c(0L, -ind_b[ind_v == v])), numeric(1))
  maxlead   = vapply(seq_len(nvars), function(v) max(c(0L, ind_b[ind_v == v])), numeric(1))

  # auxiliary equations for lags: x@lag@k[tt + 1] - x@lag@(k-1)[tt] = 0 (x@lag@0 = x), ordered by k and reversed variable order
  lag_k = rep(seq_len(nlag), each = nvars)
  lag_v = rep(rev(seq_len(nvars)), nlag)
  lag_sel = maxlag[lag_v] >= lag_k
  lag_k = lag_k[lag_sel]; lag_v = lag_v[lag_sel]

  # auxiliary equations for leads (only if leads > tt + 1): x@lead@j[tt] - x@lead@(j-1)[tt + 1] = 0 (x@lead@0 = x), ordered by j and variable
  nlead_aux = if (nlead > 1) nlead else 0
  lead_j = rep(seq_len(nlead_aux), each = nvars)
  lead_v = rep(seq_len(nvars), nlead_aux)
  lead_sel = maxlead[lead_v] >= lead_j
  lead_j = lead_j[lead_sel]; lead_v = lead_v[lead_sel]

  nlagaux  = length(lag_k)
  nleadaux = length(lead_j)
  aux_row  = neq + c(rep(seq_len(nlagaux), 2), nlagaux + rep(seq_len(nleadaux), 2))
  aux_key  = c(colkey(lag_v, -lag_k, 1), colkey(lag_v, -(lag_k - 1), 0), colkey(lead_v, lead_j, 0), colkey(lead_v, lead_j - 1, 1))
  aux_val  = rep(c(1L, -1L, 1L, -1L), c(nlagaux, nlagaux, nleadaux, nleadaux))

  # columns with non-zero entries (for lag helpers both time indices)
  keys     = sort(unique(c(jac_key, aux_key)))
  keys_v   = (keys - 1) %% nvars + 1
  keys_rem = (keys - 1) %/% nvars
  keys_s   = keys_rem %% nshift - nlag
  keys     = sort(unique(c(keys, colkey(keys_v, keys_s, 1 - keys_rem %/% nshift)[keys_s < 0])))

  col_var   = (keys - 1) %% nvars + 1
  col_time  = ((keys - 1) %/% nvars) %/% nshift
  col_shift = ((keys - 1) %/% nvars) %% nshift - nlag

  # static variables (only exist in tt), eliminated by QR decomposition in linsys(); lag helpers are dynamic by construction
  col_static = which(col_time == 0 & col_shift >= 0 & !(colkey(col_var, col_shift, 1) %in% keys))
  col_t      = setdiff(which(col_time == 0), col_static)
  col_t1     = which(col_time == 1)

  # columns in tt and tt+1 have to refer to the same variables in the same order
  paired = identical(col_var[col_t], col_var[col_t1]) && identical(col_shift[col_t], col_shift[col_t1])

  # number of non-predetermined forward-looking variables (before and after lead expansion)
  lead_pos_full       = if (nlead > 1) lead_j * nvars + lead_v - npredet else indo
  nnonpreleadvars     = sum(setdiff(ind, npredet_ind) > (0 - npredet + nvars))
  nnonpreleadvars_ext = sum(setdiff(lead_pos_full, npredet_ind) > (0 - npredet + nvars))

  # entries sorted by column and row
  jac_col = match(jac_key, keys)
  aux_col = match(aux_key, keys)
  jac_ord = order(jac_col, jac_eq)
  aux_ord = order(aux_col, aux_row)

  out = list(n_row               = as.integer(neq + nlagaux + nleadaux),
             n_col               = length(keys),
             ins_idx             = as.integer((indo + npredet + nvars * nlag - 1) %% nvars + 1),
             jac_src             = as.integer(jac_src[jac_ord]),
             jac_row             = as.integer(jac_eq[jac_ord]),
             jac_col             = as.integer(jac_col[jac_ord]),
             aux_row             = as.integer(aux_row[aux_ord]),
             aux_col             = as.integer(aux_col[aux_ord]),
             aux_val             = aux_val[aux_ord],
             col_static          = as.integer(col_static),
             col_t               = as.integer(col_t),
             col_t1              = as.integer(col_t1),
             col_var             = as.integer(col_var),
             col_shift           = as.integer(col_shift),
             paired              = paired,
             neq_lagexp          = as.integer(neq + nlagaux + nleadaux),
             nnonpreleadvars     = as.integer(nnonpreleadvars),
             nnonpreleadvars_ext = as.integer(nnonpreleadvars_ext))

  if (add_names) {
    col_names = paste0(vars[col_var],
                       ifelse(col_shift < 0, paste0("@lag@", -col_shift), ifelse(col_shift > 0, paste0("@lead@", col_shift), "")),
                       ifelse(col_time == 0, "[tt]", "[tt + 1]"))
    out$col_names = gsub("][", ", ", col_names, fixed = TRUE)
    out$row_names = c(paste0("eq_", seq_len(neq)), paste0("aux_", seq_len(nlagaux + nleadaux)))
  }

  return(out)
}

# linearized dynamic system (first-order companion form J1 * z[t] + J2 * z[t + 1] = 0) around the values x (ordered as dyncollect$vars)
# static variables are eliminated and can be recovered by: x_static[t] = static_t * z[t] + static_t1 * z[t + 1]
#   (holds for any z[t], z[t + 1] solving the reduced system, the matrices themselves are not unique)
# columns of J1 and J2 are given by col_t and col_t1 of myRmodctrl$dynsolve$lin, columns of static_t and static_t1 likewise
linsys = function(myRmodctrl, x, tt = 1, envir = parent.frame()) {

  lin = myRmodctrl[["dynsolve"]][["lin"]]
  if (is.null(lin)) stop("No information on the linearized system found in 'Rmodctrl'. Please recompile the model.")

  f = get("Rmodfunc", envir = envir)$dyn_func
  environment(f) = envir # removes bytecode compilation (if exists)

  jac = attr(f(x[lin[["ins_idx"]]], TRUE, tt), "jac")

  A = matrix(0, lin[["n_row"]], lin[["n_col"]])
  if (length(lin[["jac_src"]]) > 0) A[cbind(lin[["jac_row"]], lin[["jac_col"]])] = jac[lin[["jac_src"]]]
  if (length(lin[["aux_row"]]) > 0) A[cbind(lin[["aux_row"]], lin[["aux_col"]])] = lin[["aux_val"]]

  col_static = lin[["col_static"]]
  col_t      = lin[["col_t"]]
  col_t1     = lin[["col_t1"]]
  nstatic    = length(col_static)

  if (nstatic > 0) {

    # use QR decomposition to reduce the under-determined system (eliminate static variables)
    # we start from: A * x = 0 [A is n x m and x is m x 1, with n < m]
    # separate s static variables x_2: A_1 * x_1 + A_2 * x_2 = 0 [column order does not matter]
    # QR decomposition (Q * R = A_2): A_1 * x_1 + Q * R * x_2 = 0 [R has s upper-diagonal non-zero rows at the top and n-s zero rows below]
    # left-hand multiply by Q': Q' * A_1 * x_1 + Q' * Q * R * x_2 = 0 [use Q' * Q = I]
    # pull-back together: (Q'*A_1 R) * (x_1 x_2) = \tilde{A} * x = 0
    # block-recursion [first s rows give x_2 = -R^(-1) * Q_1' * A_1 * x_1] => remove first s equations/rows (where R is non-zero)
    #   and the corresponding x_2 columns in \tilde{A}
    static_qr = qr(A[, col_static, drop = FALSE])
    if (static_qr$rank < nstatic) stop("Static variables cannot be eliminated (rank deficient).")

    static_t  = -qr.coef(static_qr, A[, col_t, drop = FALSE])
    static_t1 = -qr.coef(static_qr, A[, col_t1, drop = FALSE])

    A = t(qr.Q(static_qr, complete = TRUE)) %*% A
    A = A[-seq_len(nstatic), , drop = FALSE]

  } else {
    static_t  = matrix(0, 0, length(col_t))
    static_t1 = matrix(0, 0, length(col_t1))
  }

  return(list(J1 = A[, col_t, drop = FALSE], J2 = A[, col_t1, drop = FALSE], static_t = static_t, static_t1 = static_t1))
}

# check Blanchard-Kahn conditions
checkBK = function(myRmodctrl, stopifviolated = TRUE, width = getOption("width"), envir = parent.frame()) {

  if (!myRmodctrl$is_dynamic) return(invisible(0))

  lin = myRmodctrl[["dynsolve"]][["lin"]]
  x   = eval(str2lang(paste0("c(", paste0(myRmodctrl$guess$x0ss, collapse = ", "), ")")), envir = envir)

  sys = tryCatch(linsys(myRmodctrl, x, 1, envir = envir),
                 error = function(e) {
                   cat("Failed to linearize the model: ", conditionMessage(e), "\n\n", sep = "")
                   if (stopifviolated) stop("Stopped execution!")
                   return(NULL)
                 })
  if (is.null(sys)) return(invisible(integer(0)))

  J1 = sys[["J1"]]
  J2 = sys[["J2"]]

  # FOR DEBUGGING (with column names):
  # > lin = genlinstruct(myRmodctrl, add_names = TRUE) # regenerate lin with names
  # > myRmodctrl$dynsolve$lin = lin
  # > sys = linsys(myRmodctrl, x, 1, envir = envir)
  # > colnames(sys$J1) = lin$col_names[lin$col_t]

  # remaining static equations
  static_eq = which(rowSums(abs(J2)) < 1e-14)
  nstatic   = length(lin[["col_static"]])

  cat(blanks("    No. equations:", 35), formatC(myRmodctrl$dynsolve$nendo, format = "d", digits = 0, width = 4), sep = "")
  if (lin[["neq_lagexp"]] > 0) {
    cat("\n", blanks("    - after lag/lead expansion:", 35), formatC(lin[["neq_lagexp"]], format = "d", digits = 0, width = 4), sep = "")
  }
  cat("\n", blanks("    - of which static:", 35), formatC(length(static_eq) + nstatic, format = "d", digits = 0, width = 4), sep = "")
  if (nstatic > 0) {
    cat("\n", blanks("    - of which eliminated:", 35), formatC(nstatic, format = "d", digits = 0, width = 4), sep = "")
  }
  cat("\n")

  # compute generalized eigenvalues from J1 and J2
  tryCatch({eigval = sort(abs(geigen::geigen(-J1, J2, FALSE, TRUE)$values), decreasing = TRUE)},
           error = function(e) {
            cat("Failed to compute eigenvalues of linearized system. Check your equations!\n\n")
            if (stopifviolated) stop("Stopped execution!")
            })
  if (!exists("eigval")) return(invisible(integer(0)))

  eigval_g1 = eigval[eigval > 1]

  nnonpreleadvars     = lin[["nnonpreleadvars"]]
  nnonpreleadvars_ext = lin[["nnonpreleadvars_ext"]]

  cat(blanks("    No. |eigenvalues|:", 35), formatC(length(eigval), format = "d", digits = 0, width = 4), sep = "")
  cat("  =>  [", onlyshowfirst(sprintf("%.4f", eigval), width - 35 - 10), "]\n", sep = "")
  cat(blanks("    No. |eigenvalues| > 1:", 35), formatC(length(eigval_g1), format = "d", digits = 0, width = 4), "\n", sep = "")
  cat(blanks("    No. non-pred. forw.-look. vars:", 35),
      formatC(nnonpreleadvars_ext, format = "d", digits = 0, width = 4),
      if (nnonpreleadvars < nnonpreleadvars_ext) " (lead-expanded)" else "", "\n", sep = "")

  if (nnonpreleadvars_ext == length(eigval_g1)) {
    cat("    => Blanchard-Kahn conditions fulfilled!\n\n")
  } else if (nnonpreleadvars_ext < length(eigval_g1)) {
    cat("    Blanchard-Kahn conditions NOT fulfilled! [ No. of non-pred. forward-look. vars < No. of |eigenvalues| > 1 ]\n")
    if (stopifviolated) stop("Stopped execution!")
  } else {
    cat("    Blanchard-Kahn conditions NOT fulfilled! [ No. of non-pred. forward-look. vars > No. of |eigenvalues| > 1 ]\n")
    if (stopifviolated) stop("Stopped execution!")
  }
  cat(strrep("=", width - 1), "\n\n", sep = "")

  return(invisible(eigval))
}

fprintvals = function(vals, valnames, indent = 4L, col_space = 3L, fill_space  = 2L, width = getOption("width")) {

  vals_str    = sprintf("%.5f", vals)
  pairlen     = nchar(valnames) + 1 + fill_space + nchar(vals_str) + col_space
  cols        = floor((width - indent + col_space) / max(pairlen))

  rows        = ceiling(length(valnames) / cols)
  fill_elem   = rows * cols - length(valnames)

  name_mat    = matrix(c(valnames, rep("", fill_elem)), rows, cols)
  val_mat     = matrix(c(vals_str, rep(NA, fill_elem)), rows, cols)

  val_mat_tmp = nchar(val_mat)
  val_mat_tmp[is.na(val_mat_tmp)] = 0
  char_mat    = nchar(name_mat) + val_mat_tmp

  col_maxchar = apply(char_mat, 2, max)

  cat(strrep("=", width - 1), "\n\nCalibration values:\n", sep = "")

  for (i in seq_len(rows)) {
  cat(strrep(" ", indent))
    for (j in seq_len(cols)) {
      if (!is.na(val_mat[i, j])) {
        cat(name_mat[i, j], ":", strrep(" ", col_maxchar[j] - char_mat[i, j] + fill_space), val_mat[i, j], strrep(" ", col_space), sep = "")
      }
    }
  cat("\n")
  }
  cat("\n", strrep("=", width - 1), "\n\n", sep = "")
}

onlyshowfirst = function(strvec, width = getOption("width")) {
  txt_1 = ", ... only first "
  txt_2 = " shown"

  lengths = cumsum(nchar(strvec) + 2) + nchar(seq_along(strvec)) # 2 = one space, one comma

  if (lengths[length(strvec)] > width) {
    last_item = which(lengths < (width - nchar(txt_1) - nchar(txt_2)))
    last_item = if (length(last_item) == 0) 1 else max(last_item)
    return(structure(paste0(paste0(strvec[seq_len(last_item)], collapse = ", "), txt_1, last_item, txt_2), "last_item" = last_item))
  } else {
    return(structure(paste0(strvec, collapse = ", "), "last_item" = NULL))
  }
}

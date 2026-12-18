# +++++++++++++++++++++++++++ numerical integration ++++++++++++++++++++++++++ #
# put all functions related to numerical integration (integrate()) and Leibniz-rule differentiation here
# (C++ implementation in inst/resources/integrate.h)

# central numerical integration settings for R (stats::integrate)
Rmod_int_opts = list(
  rel.tol      = 1e-10,
  abs.tol      = 1e-12,
  subdivisions = 100L
)

# internal naming prefixes for lowered integral wrappers and Leibniz integrand derivatives
Rmod_int_prefix = "Rmod_int__"
Rmod_df_prefix  = "Rmod_df__"

# extracts formal argument names for each definition in the 'func' block (resolving partial() definitions)
int_func_formals = function(func_str) {

  out = list()
  if (length(func_str) == 0) return(out)

  fnames = getlhs(func_str)
  rhs    = getrhs(func_str)
  pending = list()

  for (ii in seq_along(func_str)) {
    expr = str2lang(rhs[ii])
    if (is.call(expr) && identical(expr[[1]], as.name("function"))) {
      out[[fnames[ii]]] = names(expr[[2]])
    } else if (is.call(expr) && identical(expr[[1]], as.name("partial")) && length(expr) >= 2 && is.name(expr[[2]])) {
      pending[[fnames[ii]]] = as.character(expr[[2]])
    }
  }

  # resolve partial() references (handles chained partials regardless of definition order)
  for (iter in seq_along(pending)) {
    resolved = character(0)
    for (nm in names(pending)) {
      src = pending[[nm]]
      if (src %in% names(out)) {
        out[[nm]] = out[[src]]
        resolved = c(resolved, nm)
      }
    }
    pending[resolved] = NULL
    if (length(pending) == 0) break
  }

  return(out)
}

# validates and lowers all integrate(f, lower, upper, ...) calls in a vector of expressions to Rmod_int__<f>(lower, upper, ...)
# returns list(str = lowered stringvec, targets = unique names of integrated user functions)
int_lower_block = function(stringvec, func_formals, orig_info, block, errortype = "grammar") {

  if (length(stringvec) == 0 || !any(strdet(stringvec, "\\bintegrate\\s*\\("))) {
    return(list("str" = stringvec, "targets" = character(0)))
  }

  targets = character(0)
  numerr  = 0L

  report_err = function(cl, str_err, hint = NULL) {
    numerr <<- numerr + 1L
    Rmoderr(deparse0(cl), str_err = str_err, show = "line", orig_info = orig_info, errortype = errortype, hint = hint)
  }

  base_sig = function(f, lower, upper, ...) NULL

  rewrite = function(e) {
    if (!is.call(e)) return(e)

    # recurse into arguments first (supports nested integrate() calls in bounds or extra arguments)
    for (i in seq_along(e)[-1]) {
      if (!identical(e[[i]], quote(expr = ))) e[[i]] = rewrite(e[[i]])
    }

    if (!is.name(e[[1]]) || !identical(as.character(e[[1]]), "integrate")) return(e)

    matched = tryCatch(match.call(base_sig, e, expand.dots = FALSE), error = function(err) NULL)
    if (is.null(matched)) {
      report_err(e, "invalid arguments in 'integrate()'",
                 hint = "Usage: integrate(f, lower, upper, ...), where 'f' is a user-defined function from the 'func' block.")
      return(e)
    }

    ml = as.list(matched)[-1]
    missing_base = setdiff(c("f", "lower", "upper"), names(ml))
    if (length(missing_base) > 0) {
      report_err(e, "missing argument '" %+% missing_base[1] %+% "' in 'integrate()'",
                 hint = "Usage: integrate(f, lower, upper, ...).")
      return(e)
    }

    f_arg = ml[["f"]]
    if (!is.name(f_arg) || !(as.character(f_arg) %in% names(func_formals))) {
      report_err(e, "first argument of 'integrate()' must be a user-defined function from the 'func' block",
                 hint = "Define the integrand in the 'func' block, e.g. 'f = function(x) ...', and pass 'f' to 'integrate(f, lower, upper)'.")
      return(e)
    }

    fname  = as.character(f_arg)
    f_args = func_formals[[fname]]
    if (length(f_args) == 0) {
      report_err(e, "cannot integrate function '" %+% fname %+% "()' with no arguments",
                 hint = "The integrand must take at least one argument (the integration variable).")
      return(e)
    }

    extra_names  = f_args[-1]
    dots_list    = if ("..." %in% names(ml)) as.list(ml[["..."]]) else list()
    extra_ordered = list()

    if (length(extra_names) == 0) {
      if (length(dots_list) > 0) {
        report_err(e, "unsupported additional argument in 'integrate()'",
                   hint = "'" %+% fname %+% "(" %+% f_args[1] %+% ")' takes only the integration variable '" %+% f_args[1] %+% "'.")
        return(e)
      }
    } else {
      # match forwarded extra arguments against the non-integration formal arguments of f
      extra_sig = function() NULL
      formals(extra_sig) = stats::setNames(rep(list(quote(expr = )), length(extra_names)), extra_names)
      extra_call = as.call(c(list(as.name(fname)), dots_list))
      extra_matched = tryCatch(match.call(extra_sig, extra_call), error = function(err) NULL)
      if (is.null(extra_matched)) {
        report_err(e, "invalid additional argument(s) in 'integrate()'",
                   hint = "Expected arguments for '" %+% fname %+% "': lower, upper, " %+% paste0(extra_names, collapse = ", ") %+% ".")
        return(e)
      }
      eml = as.list(extra_matched)[-1]
      missing_extra = setdiff(extra_names, names(eml))
      if (length(missing_extra) > 0) {
        report_err(e, "missing argument '" %+% missing_extra[1] %+% "' for '" %+% fname %+% "()' in 'integrate()'",
                   hint = "Expected arguments for '" %+% fname %+% "': lower, upper, " %+% paste0(extra_names, collapse = ", ") %+% ".")
        return(e)
      }
      extra_ordered = unname(eml[extra_names])
    }

    targets <<- c(targets, fname)
    wname = Rmod_int_prefix %+% fname
    return(as.call(c(list(as.name(wname), ml[["lower"]], ml[["upper"]]), extra_ordered)))
  }

  out_str = character(length(stringvec))
  for (ii in seq_along(stringvec)) {
    expr = parse(text = stringvec[ii], keep.source = FALSE)[[1]]
    out_str[ii] = deparse_niceops(rewrite(expr))
  }

  if (numerr > 0L) {
    cli::cli_alert_danger("{numerr} {errortype} error{cli::qty(numerr)}{?s} found in '{block}' block.")
    stop0(errortype)
  }

  return(list("str" = out_str, "targets" = unique(targets)))
}

# builds the R wrapper function definition string for an integrated function fname
int_wrapper_def = function(fname, f_args) {
  wname      = Rmod_int_prefix %+% fname
  extra_args = f_args[-1]
  sig_args   = c("Rmod_lb", "Rmod_ub", extra_args)
  call_args  = c(fname, "Rmod_lb", "Rmod_ub", extra_args)
  return(wname %+% " = function(" %+% paste0(sig_args, collapse = ", ") %+% ") .Rmod_integrate(" %+% paste0(call_args, collapse = ", ") %+% ")")
}

# builds Leibniz derivative rules (in a fresh copy of base_drule) and derivative metadata specs for integral wrappers
# full = TRUE: includes implicit model parameters (addparamargs) as leading arguments (for calib_full_str)
int_build_drule = function(targets, func_formals, addparamargs = NULL, full = FALSE, base_drule = Deriv::drule) {

  drule = list2env(as.list(base_drule), parent = emptyenv())
  specs = list()

  for (fn in targets) {
    wname      = Rmod_int_prefix %+% fn
    f_args     = func_formals[[fn]]
    extra_args = f_args[-1]

    add_p = character(0)
    if (full && !is.null(addparamargs) && (fn %in% names(addparamargs)) && nchar(addparamargs[[fn]]) > 0) {
      add_p = unlist(strsplit(nospaces(addparamargs[[fn]]), ","))
      add_p = add_p[nzchar(add_p)]
    }

    rules = list()
    rules[["Rmod_lb"]] = call("-", as.call(c(list(as.name(fn)), lapply(c(add_p, "Rmod_lb", extra_args), as.name))))
    rules[["Rmod_ub"]] = as.call(c(list(as.name(fn)), lapply(c(add_p, "Rmod_ub", extra_args), as.name)))

    for (arg in c(add_p, extra_args)) {
      df_name     = Rmod_df_prefix %+% fn %+% "__" %+% arg
      int_df_name = Rmod_int_prefix %+% df_name
      rules[[arg]] = as.call(c(list(as.name(int_df_name)), lapply(c(add_p, "Rmod_lb", "Rmod_ub", extra_args), as.name)))

      specs[[int_df_name]] = list(
        df_name   = df_name,
        int_name  = int_df_name,
        base_fn   = fn,
        arg       = arg,
        formals   = f_args,
        addparams = add_p,
        addparam_str = if (!is.null(addparamargs) && (fn %in% names(addparamargs))) addparamargs[[fn]] else ""
      )
    }

    drule[[wname]] = rules
  }

  return(list("drule" = drule, "specs" = specs))
}

# returns named vector of addparamargs for all integral wrappers / derivative functions occurring in code
int_addparamargs_for_specs = function(specs, base_addparamargs = NULL) {
  out = character(0)
  if (!is.null(base_addparamargs)) out = c(out, base_addparamargs)
  for (sp in specs) {
    out[sp[["df_name"]]]  = sp[["addparam_str"]]
    out[sp[["int_name"]]] = sp[["addparam_str"]]
  }
  return(out)
}

# materializes symbolic derivative integrands (Rmod_df__*) and their integral wrappers (Rmod_int__Rmod_df__*)
# that are actually referenced in 'code' (generated Jacobians or partial() definitions)
int_materialize_derivs = function(code, specs, temp_env, drule, cache.exp = TRUE, full = FALSE, all_addparamargs = NULL) {

  df_str    = character(0)
  df_names  = character(0)
  int_str   = character(0)
  int_names = character(0)
  addp      = character(0)
  f_formals = list()

  if (length(code) == 0 || length(specs) == 0) {
    return(list("df_names" = df_names, "df_str" = df_str, "int_names" = int_names, "int_str" = int_str,
                "addparamargs" = addp, "formals" = f_formals))
  }

  code_flat = paste0(code, collapse = "\n")

  for (int_nm in names(specs)) {
    if (!strdet(code_flat, "\\b" %+% escape_regex(int_nm) %+% "\\s*\\(")) next

    sp = specs[[int_nm]]
    base_fun = get(sp[["base_fn"]], envir = temp_env)
    df_fun   = Deriv_noderiv(base_fun, sp[["arg"]], cache.exp = cache.exp, env = temp_env, drule = drule)

    # in calib (full = TRUE), strip the prepended implicit parameter formals so the runtime R function reads them from envir
    if (full && length(sp[["addparams"]]) > 0) {
      frm = formals(df_fun)
      keep = setdiff(names(frm), sp[["addparams"]])
      formals(df_fun) = frm[keep]
    }

    dep = paste(deparse(df_fun, width.cutoff = 500L), collapse = "\n")
    if (full && !is.null(all_addparamargs)) {
      dep = full2normdef(dep, all_addparamargs)
    }

    df_nm  = sp[["df_name"]]
    df_def = df_nm %+% " = " %+% dep
    w_def  = int_wrapper_def(df_nm, sp[["formals"]])

    df_names  = c(df_names, df_nm)
    df_str    = c(df_str, df_def)
    int_names = c(int_names, int_nm)
    int_str   = c(int_str, w_def)
    addp[df_nm]  = sp[["addparam_str"]]
    addp[int_nm] = sp[["addparam_str"]]
    f_formals[[df_nm]] = sp[["formals"]]
  }

  return(list("df_names" = df_names, "df_str" = df_str, "int_names" = int_names, "int_str" = int_str,
              "addparamargs" = addp, "formals" = f_formals))
}

# merges newly materialized derivative integrands/wrappers into Rmodobj$integrate (deduplicating existing entries)
int_merge_derivs = function(int_info, mat, for_cpp = FALSE) {

  if (is.null(int_info) || is.null(mat) || length(mat[["df_names"]]) == 0) return(int_info)

  new_df = setdiff(mat[["df_names"]], int_info[["deriv_names"]])
  if (length(new_df) > 0) {
    idx = match(new_df, mat[["df_names"]])
    int_info$deriv_names   = c(int_info[["deriv_names"]],   mat[["df_names"]][idx])
    int_info$deriv_str     = c(int_info[["deriv_str"]],     mat[["df_str"]][idx])
    int_info$wrapper_names = c(int_info[["wrapper_names"]], mat[["int_names"]][idx])
    int_info$wrapper_str   = c(int_info[["wrapper_str"]],   mat[["int_str"]][idx])
    for (nm in mat[["df_names"]][idx]) {
      int_info$formals[[nm]] = mat[["formals"]][[nm]]
      int_info$addparamargs[nm] = mat[["addparamargs"]][[nm]]
      int_info$addparamargs[Rmod_int_prefix %+% nm] = mat[["addparamargs"]][[nm]]
    }
  }

  if (for_cpp) {
    new_cpp = setdiff(mat[["df_names"]], int_info[["deriv_cpp_names"]])
    if (length(new_cpp) > 0) {
      idx = match(new_cpp, mat[["df_names"]])
      int_info$deriv_cpp_names = c(int_info[["deriv_cpp_names"]], mat[["df_names"]][idx])
      int_info$deriv_cpp_str   = c(int_info[["deriv_cpp_str"]],   mat[["df_str"]][idx])
      int_info$cpp_targets     = unique(c(int_info[["cpp_targets"]], mat[["df_names"]][idx]))
    }
  }

  int_info$internal_funcs = c(".Rmod_integrate", int_info[["deriv_names"]], int_info[["wrapper_names"]])
  return(int_info)
}

# checks if a function defined via partial() in 'func' introduced any integral derivative wrappers (Rmod_int__Rmod_df__*)
# and resolves them iteratively so subsequent differentiation (ss/dyn/calib) has full Leibniz rules
int_resolve_partials = function(func_str, int_targets, func_formals, addparamargs, cache.exp = TRUE) {

  extra_df_names  = character(0)
  extra_df_str    = character(0)
  extra_int_names = character(0)
  extra_int_str   = character(0)
  all_targets     = int_targets
  all_formals     = func_formals
  all_addp        = addparamargs

  if (length(int_targets) == 0 || !any(strdet(func_str, "\\bpartial\\s*\\("))) {
    return(list("targets" = all_targets, "formals" = all_formals, "addparamargs" = all_addp,
                "df_names" = extra_df_names, "df_str" = extra_df_str,
                "int_names" = extra_int_names, "int_str" = extra_int_str))
  }

  repeat {
    dr = int_build_drule(all_targets, all_formals, all_addp, full = FALSE)
    tmp_env = new.env()
    assign(".use_interm_terms", cache.exp, envir = tmp_env)
    assign(".Rmod_drule", dr[["drule"]], envir = tmp_env)
    w_defs = vapply(all_targets, function(fn) int_wrapper_def(fn, all_formals[[fn]]), character(1), USE.NAMES = FALSE)
    for (s in c(extra_df_str, w_defs, func_str)) eval(parse(text = s), envir = tmp_env)

    # deparse all evaluated partial() functions to inspect whether they reference Rmod_int__Rmod_df__*
    partial_idx = which(strdet(func_str, "\\bpartial\\s*\\("))
    partial_bodies = vapply(getlhs(func_str[partial_idx]), function(nm) {
      paste(deparse(get(nm, envir = tmp_env), width.cutoff = 500L), collapse = "\n")
    }, character(1))

    mat = int_materialize_derivs(partial_bodies, dr[["specs"]], tmp_env, dr[["drule"]], cache.exp = cache.exp, full = FALSE)
    new_df = setdiff(mat[["df_names"]], extra_df_names)
    if (length(new_df) == 0) break

    keep = match(new_df, mat[["df_names"]])
    extra_df_names  = c(extra_df_names, mat[["df_names"]][keep])
    extra_df_str    = c(extra_df_str, mat[["df_str"]][keep])
    extra_int_names = c(extra_int_names, mat[["int_names"]][keep])
    extra_int_str   = c(extra_int_str, mat[["int_str"]][keep])
    all_targets     = unique(c(all_targets, mat[["df_names"]][keep]))
    for (nm in mat[["df_names"]][keep]) {
      all_formals[[nm]] = mat[["formals"]][[nm]]
      all_addp[nm] = mat[["addparamargs"]][[nm]]
      all_addp[Rmod_int_prefix %+% nm] = mat[["addparamargs"]][[nm]]
    }
  }

  return(list("targets" = all_targets, "formals" = all_formals, "addparamargs" = all_addp,
              "df_names" = extra_df_names, "df_str" = extra_df_str,
              "int_names" = extra_int_names, "int_str" = extra_int_str))
}

# runtime numerical integrator for R (non-AD version)
# NOTE: deparsed into generated R code (see gen_int_Rmodobj()), hence self-contained
# central quadrature settings from Rmod_int_opts are substituted into the defaults by gen_int_helper_code()
rmod_integrate_num = function(f, lower, upper, ...) {
  if (is.na(lower) || is.na(upper)) return(NaN)
  if (lower == upper) return(if (is.finite(lower)) 0.0 else NaN)
  sign_mult = 1.0
  if (lower > upper) {
    tmp = lower; lower = upper; upper = tmp
    sign_mult = -1.0
  }
  use_scalar = FALSE
  fn = function(xv) {
    if (!use_scalar) {
      res = tryCatch(f(xv, ...), error = function(e) NULL)
      if (!is.null(res) && is.numeric(res) && length(res) == length(xv)) return(res)
      use_scalar <<- TRUE
    }
    vapply(xv, function(xi) as.numeric(f(xi, ...)), numeric(1))
  }
  out = tryCatch(
    stats::integrate(fn, lower, upper,
                     rel.tol = Rmod_int_opts[["rel.tol"]],
                     abs.tol = Rmod_int_opts[["abs.tol"]],
                     subdivisions = Rmod_int_opts[["subdivisions"]])[["value"]],
    error = function(e) NaN
  )
  return(sign_mult * out)
}

# runtime numerical integrator for R with Leibniz-rule AD via the 'dual' package
# handles dual bounds, dual extra arguments, AND dual parameters captured from the function's environment (calib AD)
# NOTE: deparsed into generated R code (see gen_int_Rmodobj()), hence self-contained
rmod_integrate_dual = function(f, lower, upper, ...) {
  lb_dual = inherits(lower, "dual")
  ub_dual = inherits(upper, "dual")
  av = if (lb_dual) lower@f else lower
  bv = if (ub_dual) upper@f else upper
  args = list(...)
  args_dual = vapply(args, function(a) inherits(a, "dual"), logical(1))

  n = 0L
  if (lb_dual) n = length(lower@grad)
  if (ub_dual && n == 0L) n = length(upper@grad)
  if (any(args_dual) && n == 0L) n = length(args[[which(args_dual)[1]]]@grad)

  if (is.na(av) || is.na(bv)) {
    if (n > 0L) return(dual::dual(NaN, rep(NaN, n)))
    return(NaN)
  }

  eval_f = function(xi) do.call(f, c(list(xi), args))
  val_of = function(r) if (inherits(r, "dual")) r@f else as.numeric(r)

  if (av == bv) {
    if (!is.finite(av)) {
      if (n > 0L) return(dual::dual(NaN, rep(NaN, n)))
      return(NaN)
    }
    if (n == 0L) return(0.0)
    grad = numeric(n)
    if (lb_dual && any(is.na(lower@grad) | (lower@grad != 0))) grad = grad - val_of(eval_f(av)) * lower@grad
    if (ub_dual && any(is.na(upper@grad) | (upper@grad != 0))) grad = grad + val_of(eval_f(bv)) * upper@grad
    return(dual::dual(0.0, grad))
  }

  sign_mult = 1.0
  lo = av; hi = bv
  if (lo > hi) {
    lo = bv; hi = av; sign_mult = -1.0
  }

  safe_int = function(g) {
    tryCatch(
      stats::integrate(g, lo, hi,
                       rel.tol = Rmod_int_opts[["rel.tol"]],
                       abs.tol = Rmod_int_opts[["abs.tol"]],
                       subdivisions = Rmod_int_opts[["subdivisions"]])[["value"]],
      error = function(e) NaN
    )
  }

  active = NULL
  integrand_dual = FALSE
  f_val = function(xv) {
    vapply(xv, function(xi) {
      r = eval_f(xi)
      if (inherits(r, "dual")) {
        if (!integrand_dual) {
          integrand_dual <<- TRUE
          if (n == 0L) n <<- length(r@grad)
          active <<- logical(length(r@grad))
        }
        active <<- active | (is.na(r@grad) | (r@grad != 0))
        return(r@f)
      }
      return(as.numeric(r))
    }, numeric(1))
  }

  val = sign_mult * safe_int(f_val)

  if (!lb_dual && !ub_dual && !integrand_dual) return(val)

  grad = numeric(n)
  if (lb_dual && any(is.na(lower@grad) | (lower@grad != 0))) grad = grad - val_of(eval_f(av)) * lower@grad
  if (ub_dual && any(is.na(upper@grad) | (upper@grad != 0))) grad = grad + val_of(eval_f(bv)) * upper@grad

  if (integrand_dual && any(active)) {
    for (k in which(active)) {
      f_dk = function(xv) {
        vapply(xv, function(xi) {
          r = eval_f(xi)
          if (inherits(r, "dual")) r@grad[k] else 0.0
        }, numeric(1))
      }
      grad[k] = grad[k] + sign_mult * safe_int(f_dk)
    }
  }

  return(dual::dual(val, grad))
}

# generates (self-contained) R code for .Rmod_integrate with central Rmod_int_opts inlined
gen_int_helper_code = function(use_ad = FALSE) {
  tmp_env = new.env()
  tmp_env$.Rmod_integrate = if (use_ad) rmod_integrate_dual else rmod_integrate_num
  code = func2str(".Rmod_integrate", envir = tmp_env)
  code = mathrepl(code, "Rmod_int_opts[[\"rel.tol\"]]",      as.character(Rmod_int_opts[["rel.tol"]]))
  code = mathrepl(code, "Rmod_int_opts[[\"abs.tol\"]]",      as.character(Rmod_int_opts[["abs.tol"]]))
  code = mathrepl(code, "Rmod_int_opts[[\"subdivisions\"]]", as.character(Rmod_int_opts[["subdivisions"]]) %+% "L")
  return(c("# numerical integration helper (Rmod integrate())", code, ""))
}

# generates all R helper code needed for numerical integration in an Rmodobj
gen_int_Rmodobj = function(Rmodobj) {
  int_info = Rmodobj[["integrate"]]
  if (is.null(int_info) || length(int_info[["wrapper_str"]]) == 0) return(character(0))
  use_ad = isTRUE(Rmodobj[["option"]][["use.ad"]]) || isTRUE(Rmodobj[["option"]][["use.ad.calib"]])
  out = gen_int_helper_code(use_ad = use_ad)
  if (length(int_info[["deriv_str"]]) > 0) {
    out = c(out, "# symbolic integrand derivatives for Leibniz rule", int_info[["deriv_str"]], "")
  }
  out = c(out, "# integral wrapper functions", int_info[["wrapper_str"]], "")
  return(out)
}

# generates C++ definition for a single integral wrapper Rmod_int__<fn>
int_wrapper_cpp = function(fn, f_args, addparams = character(0), AD = FALSE) {

  wname      = Rmod_int_prefix %+% fn
  extra_args = f_args[-1]
  addparams  = addparams[nzchar(addparams)]
  params_decl = if (length(addparams) > 0) paste("double", addparams) else character(0)

  if (!AD) {
    sig_args  = c(params_decl, paste("_T", c("Rmod_lb", "Rmod_ub", extra_args)))
    call_args = paste0(c(addparams, "_x", extra_args), collapse = ", ")
    head = "inline _T " %+% wname %+% "(" %+% paste0(sig_args, collapse = ", ") %+% ")"
    body = "\treturn Rmod::integrate([&](const double _x) { return " %+% fn %+% "(" %+% call_args %+% "); }, Rmod_lb, Rmod_ub);"
    return(c(head, "{", body, "}"))
  }

  all_val_args = c("Rmod_lb", "Rmod_ub", extra_args)
  targs        = "_targ_" %+% all_val_args
  head         = "template <" %+% paste0("typename ", targs, collapse = ", ") %+% ">\n" %+%
                 "inline Rmod::ad_t<" %+% paste0(targs, collapse = ", ") %+% "> " %+% wname %+% "(" %+%
                 paste0(c(params_decl, "const " %+% targs %+% "& _arg_" %+% all_val_args), collapse = ", ") %+% ")"

  lam_extra_params = if (length(extra_args) > 0) paste0("const auto& _a", seq_along(extra_args)) else character(0)
  lam_extra_args   = if (length(extra_args) > 0) paste0("_a", seq_along(extra_args)) else character(0)
  lam_sig          = paste0(c("const double _x", lam_extra_params), collapse = ", ")
  fn_call_args     = paste0(c(addparams, "_x", lam_extra_args), collapse = ", ")
  ad_call_args     = paste0(paste0("_arg_", all_val_args), collapse = ", ")

  body = "\treturn Rmod::integrate_ad([&](" %+% lam_sig %+% ") { return " %+% fn %+% "(" %+% fn_call_args %+% "); }, " %+% ad_call_args %+% ");"
  return(c(head, "{", body, "}"))
}

# masks Rmod_int__* calls with all-constant arguments as opaque symbols so Deriv::Simplify() does not attempt to constant-fold them
int_mask_const_calls = function(expr) {
  map = list()
  walk = function(e) {
    if (!is.call(e)) return(e)
    for (i in seq_along(e)[-1]) {
      if (!identical(e[[i]], quote(expr = ))) e[[i]] = walk(e[[i]])
    }
    if (is.name(e[[1]]) && startsWith(as.character(e[[1]]), Rmod_int_prefix) && length(all.vars(e)) == 0) {
      key = "Rmod_constint__" %+% (length(map) + 1L)
      map[[key]] <<- e
      return(as.name(key))
    }
    return(e)
  }
  masked = walk(expr)
  return(list("expr" = masked, "map" = map))
}

# restores masked Rmod_constint__* placeholders in a language object or character vector
int_unmask_const_calls = function(obj, map) {
  if (length(map) == 0) return(obj)
  if (is.character(obj)) {
    for (key in rev(names(map))) {
      obj = strrepl(obj, "\\b" %+% key %+% "\\b", deparse0(map[[key]]))
    }
    return(obj)
  }
  walk = function(e) {
    if (is.name(e) && (as.character(e) %in% names(map))) return(map[[as.character(e)]])
    if (!is.call(e)) return(e)
    for (i in seq_along(e)) {
      if (!identical(e[[i]], quote(expr = ))) e[[i]] = walk(e[[i]])
    }
    return(e)
  }
  return(walk(obj))
}

# Deriv::Simplify() wrapper that prevents constant-folding of Rmod_int__* calls with constant arguments
safe_simplify = function(expr) {
  is_chr = is.character(expr)
  lang   = if (is_chr) str2lang(expr) else expr
  m      = int_mask_const_calls(lang)
  res    = Deriv::Simplify(m[["expr"]])
  res    = int_unmask_const_calls(res, m[["map"]])
  return(if (is_chr) deparse0(res) else res)
}

# returns the lines to be added to the head of funcs.cpp to include integrate.h (if required) and whether Boost.Math (BH) is required
int_cpp_head = function(cpp_code) {
  used = any(strdet(cpp_code, "\\bRmod::integrate(_ad)?\\s*\\("))
  if (!used) return(list("head" = character(0), "boost" = FALSE))
  if (!requireNamespace("BH", quietly = TRUE)) {
    stoperr("dependencies", "Using integrate() in a model compiled to C++ requires the 'BH' package!\n")
  }
  return(list("head" = c("#include \"integrate.h\"", ""), "boost" = TRUE))
}

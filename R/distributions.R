# +++++++++++++++++++++++++++ distribution functions +++++++++++++++++++++++++++ #
# put all functions related to the support of parametric distribution functions (pdfs and cdfs) here
# (derivative rules are defined in .onLoad() in aaa.R, the C++ versions in inst/resources/distributions.h)

# supported signatures of distribution functions in Rmod models: cut-off value/quantile and the key parameters of the distribution
# (additional options of the R implementations, e.g. lower.tail, log, log.p or scale, are not supported)
Rmod_distr_sigs = list(
  dnorm    = function(x, mean = 0, sd = 1) NULL,
  pnorm    = function(q, mean = 0, sd = 1) NULL,
  dlnorm   = function(x, meanlog = 0, sdlog = 1) NULL,
  plnorm   = function(q, meanlog = 0, sdlog = 1) NULL,
  dunif    = function(x, min = 0, max = 1) NULL,
  punif    = function(q, min = 0, max = 1) NULL,
  dexp     = function(x, rate = 1) NULL,
  pexp     = function(q, rate = 1) NULL,
  dgamma   = function(x, shape, rate = 1) NULL,
  pgamma   = function(q, shape, rate = 1) NULL,
  dbeta    = function(x, shape1, shape2) NULL,
  pbeta    = function(q, shape1, shape2) NULL,
  dgenbeta = function(x, shape1, shape2, min = 0, max = 1) NULL,
  pgenbeta = function(q, shape1, shape2, min = 0, max = 1) NULL
)

# distribution functions with arguments without a (closed-form) derivative rule
Rmod_distr_noderiv = c("pgamma", "pbeta", "pgenbeta")

# C++ functions defined in distributions.h (all and those that require Boost.Math)
Cpp_distr_funcs       = c(names(Rmod_distr_sigs), "gamma", "digamma")
Cpp_distr_funcs_boost = c("dgamma", "pgamma", "dbeta", "pbeta", "dgenbeta", "pgenbeta", "gamma", "digamma")

# rewrites calls of distribution functions to calls with positional arguments in canonical order (with default values filled in)
# required for C++, which does not support named arguments (arguments must have been checked by distr_argchk() before)
distr_positional = function(e) {

  if (is.expression(e)) return(as.expression(lapply(e, distr_positional)))
  if (!is.call(e)) return(e)

  for (i in seq_along(e)[-1]) {
    if (!identical(e[[i]], quote(expr = ))) e[[i]] = distr_positional(e[[i]])
  }

  if (!is.name(e[[1]]) || !(as.character(e[[1]]) %in% names(Rmod_distr_sigs))) return(e)

  sig     = Rmod_distr_sigs[[as.character(e[[1]])]]
  matched = as.list(match.call(sig, e))[-1]
  frm     = formals(sig)

  args = lapply(names(frm), function(nm) {
    if (!is.null(matched[[nm]])) return(matched[[nm]])
    if (identical(frm[[nm]], quote(expr = ))) stop("Missing argument '", nm, "' in ", deparse0(e), ".")
    return(frm[[nm]])
  })

  return(as.call(c(e[[1]], args)))
}

# checks that distribution functions are only called with supported arguments (see Rmod_distr_sigs)
distr_argchk = function(stringvec, orig_info, block, errortype = "grammar") {

  if (length(stringvec) == 0) return(invisible(NULL))

  calls  = extract_func_calls(parse(text = stringvec, keep.source = FALSE), names(Rmod_distr_sigs))
  numerr = 0

  for (cl in calls) {

    fname    = as.character(cl[[1]])
    sig      = Rmod_distr_sigs[[fname]]
    frm      = formals(sig)
    required = names(frm)[vapply(frm, function(x) identical(x, quote(expr = )), logical(1))]

    matched  = tryCatch(match.call(sig, cl), error = function(e) NULL)
    missing_args = if (is.null(matched)) character(0) else setdiff(required, names(matched)[-1])

    if (is.null(matched)) {
      str_err = "unsupported argument in '" %+% fname %+% "()'"
    } else if (length(missing_args) > 0) {
      str_err = "missing argument '" %+% missing_args[1] %+% "' in '" %+% fname %+% "()'"
    } else {
      next
    }

    hint = "Supported arguments are: " %+% paste0(names(frm), collapse = ", ") %+% "."
    if (fname %in% c("dgamma", "pgamma") && ("scale" %in% names(cl))) hint = hint %+% " Use 'rate = 1/scale' instead of 'scale'."

    numerr = numerr + 1
    Rmoderr(deparse0(cl), str_err = str_err, show = "line", orig_info = orig_info, errortype = errortype, hint = hint)
  }

  if (numerr > 0) {
    cli::cli_alert_danger("{numerr} {errortype} error{cli::qty(numerr)}{?s} found in '{block}' block.")
    stop0(errortype)
  }

  return(invisible(NULL))
}

# extracts function name and argument from a "Rmod_noderiv" marker in a string, i.e. a derivative rule without (closed-form) derivative
# (see .onLoad()) was used, returns NULL if there is no marker
noderiv_info = function(string) {
  marker = strextr0(paste0(string, collapse = " "), "Rmod_noderiv:[A-Za-z0-9_.]+:[A-Za-z0-9_.]+")
  if (is.na(marker)) return(NULL)
  info = strsplit(marker, ":", fixed = TRUE)[[1]]
  return(c("func" = info[2], "arg" = info[3]))
}

# user-facing error if a derivative w.r.t. an argument without derivative rule is required
stop_noderiv = function(info) {
  tmp_func = info[["func"]] # nolint
  tmp_arg  = info[["arg"]]  # nolint
  stoperr("logic", paste0("The derivative of {.code {tmp_func}()} with respect to its argument {.code {tmp_arg}} is not available. ",
                          "{.code {tmp_arg}} must not depend on model variables (or on calibrated parameters in 'calib')."))
}

# wrapper for Deriv() that throws a user-facing error if a derivative w.r.t. an argument without derivative rule is required
# (Deriv either evaluates the corresponding stop() call of the derivative rule or returns it unevaluated as part of the derivative)
# ignore_errors: other errors are ignored (returns NULL)
Deriv_noderiv = function(fstring, argstr, cache.exp, env, ignore_errors = FALSE, drule = Deriv::drule) {

  mask_map = list()
  f_in = fstring
  if (is.character(f_in) && strdet(f_in, "\\b" %+% Rmod_int_prefix)) {
    m = int_mask_const_calls(str2lang(f_in))
    if (length(m[["map"]]) > 0) {
      f_in = deparse0(m[["expr"]])
      mask_map = m[["map"]]
    }
  } else if (is.function(f_in)) {
    m = int_mask_const_calls(body(f_in))
    if (length(m[["map"]]) > 0) {
      body(f_in) = m[["expr"]]
      mask_map = m[["map"]]
    }
  }

  out = tryCatch(Deriv(f_in, argstr, cache.exp = cache.exp, env = env, drule = drule),
                 error = function(e) {
                   info = noderiv_info(conditionMessage(e))
                   if (!is.null(info)) stop_noderiv(info)
                   if (ignore_errors) return(NULL)
                   stop(e)
                 })

  if (length(mask_map) > 0 && !is.null(out)) {
    if (is.character(out)) {
      out = int_unmask_const_calls(out, mask_map)
    } else if (is.function(out)) {
      body(out) = int_unmask_const_calls(body(out), mask_map)
    }
  }

  out_str = if (is.function(out)) deparse(out, width.cutoff = 500L) else out
  info = noderiv_info(out_str)
  if (!is.null(info)) stop_noderiv(info)

  return(out)
}

# with automatic differentiation: checks at compile time that no derivative w.r.t. an argument without derivative rule is required
# (relies on Deriv, with symbolic differentiation this is checked directly in Derivstr())
noderiv_chk = function(myceq, myvars, myfuncs, envir, drule = Deriv::drule, int_specs = NULL) {

  re_noderiv = "\\b(" %+% paste0(Rmod_distr_noderiv, collapse = "|") %+% ")\\s*\\("

  # equations that (potentially) call a function without derivative rule
  if (any(strdet(myfuncs, re_noderiv))) {
    eq_chk = seq_along(myceq)
  } else {
    eq_chk = which(strdet(myceq, re_noderiv))
  }

  if (length(eq_chk) == 0) return(invisible(NULL))

  nz_pot = findnonzero(myceq, myvars)

  for (ii in eq_chk) {
    for (jj in which(nz_pot[ii, ])) {
      res = Deriv_noderiv(myceq[ii], as.character(myvars[jj]), cache.exp = FALSE, envir,
                          ignore_errors = TRUE, drule = drule) # other errors are ignored (AD might still work)
      if (!is.null(res) && !is.null(int_specs) && length(int_specs) > 0) {
        res_str = paste0(res, collapse = " ")
        for (int_nm in names(int_specs)) {
          if (strdet(res_str, "\\b" %+% escape_regex(int_nm) %+% "\\s*\\(")) {
            sp = int_specs[[int_nm]]
            Deriv_noderiv(get(sp[["base_fn"]], envir = envir), sp[["arg"]], cache.exp = FALSE, envir, ignore_errors = TRUE, drule = drule)
          }
        }
      }
    }
  }

  return(invisible(NULL))
}

# returns which C++ functions of distributions.h are used in the generated C++ code and whether Boost.Math is required
distr_cpp_used = function(cpp_code) {
  used = Cpp_distr_funcs[vapply(Cpp_distr_funcs, function(f) any(strdet(cpp_code, "\\bRmod::" %+% f %+% "\\s*\\(")), logical(1))]
  return(list("used" = used, "header" = length(used) > 0, "boost" = any(used %in% Cpp_distr_funcs_boost)))
}

# returns the lines to be added to the head of funcs.cpp to include distributions.h (if required) and whether Boost.Math is required
# (aborts if Boost.Math is required, but the BH package is not installed)
distr_cpp_head = function(cpp_code) {
  used = distr_cpp_used(cpp_code)
  if (!used[["header"]]) return(list("head" = character(0), "boost" = FALSE))
  if (used[["boost"]] && !requireNamespace("BH", quietly = TRUE)) {
    tmp_funcs = paste0(intersect(used[["used"]], Cpp_distr_funcs_boost), "()", collapse = ", ") # nolint
    stoperr("dependencies", "Using {tmp_funcs} in a model compiled to C++ requires the 'BH' package!\n")
  }
  head = c(if (used[["boost"]]) "#define RMOD_DISTR_BOOST" else NULL, "#include \"distributions.h\"", "")
  return(list("head" = head, "boost" = used[["boost"]]))
}

# lifts a function with derivative rules (as in Deriv::drule) to dual numbers (dual package) for automatic differentiation in R
# preserves the original formal signature of fun so base::args() (used by Deriv) still sees the true argument names
# falls back to fun(...) if none of the arguments is a dual number
# NOTE: deparsed into generated R code (see gen_dual_lift_code()), hence it must be self-contained
dual_lift = function(fun, rules) {

  if (is.function(attr(fun, "rmod_orig"))) fun = attr(fun, "rmod_orig") # avoid double-wrapping on repeated loads
  .rm_fun   = fun
  .rm_rules = rules
  .rm_sig   = if (is.primitive(.rm_fun)) args(.rm_fun) else .rm_fun
  .rm_frm   = formals(.rm_sig)
  force(.rm_fun)
  force(.rm_rules)
  force(.rm_frm)

  out = function() {

    .rm_mc      = match.call()
    .rm_pf      = parent.frame()
    .rm_args    = lapply(as.list(.rm_mc)[-1], eval, envir = .rm_pf)
    .rm_is_dual = vapply(.rm_args, function(a) inherits(a, "dual"), logical(1))

    if (!any(.rm_is_dual)) return(do.call(.rm_fun, .rm_args))

    .rm_vals   = lapply(.rm_args, function(a) if (inherits(a, "dual")) a@f else a)
    .rm_argnms = names(.rm_args)
    if (is.null(.rm_argnms)) .rm_argnms = rep("", length(.rm_args))

    # environment to evaluate the derivative rules (supplied arguments and default values)
    .rm_env = new.env(parent = parent.env(environment()))
    for (.rm_nm in setdiff(names(.rm_frm), "...")) {
      if (.rm_nm %in% .rm_argnms) {
        assign(.rm_nm, .rm_vals[[which(.rm_argnms == .rm_nm)[1]]], envir = .rm_env)
      } else if (!identical(.rm_frm[[.rm_nm]], quote(expr = ))) {
        eval(call("delayedAssign", .rm_nm, .rm_frm[[.rm_nm]], .rm_env, .rm_env))
      }
    }

    .rm_f    = do.call(.rm_fun, .rm_vals)
    .rm_grad = 0 * .rm_args[[which(.rm_is_dual)[1]]]@grad

    for (.rm_i in which(.rm_is_dual)) {
      if (all(.rm_args[[.rm_i]]@grad == 0)) next
      .rm_nm   = .rm_argnms[.rm_i]
      .rm_rule = .rm_rules[[.rm_nm]]
      if (is.null(.rm_rule)) stop("No derivative rule with respect to argument '", .rm_nm, "' available.", call. = FALSE)
      .rm_dfda = tryCatch(eval(.rm_rule, .rm_env), error = function(e) {
        stop("Derivative with respect to argument '", .rm_nm, "' not available: ", conditionMessage(e), call. = FALSE)
      })
      .rm_grad = .rm_grad + .rm_dfda * .rm_args[[.rm_i]]@grad
    }

    return(dual::dual(.rm_f, .rm_grad))
  }

  formals(out) = .rm_frm
  attr(out, "rmod_orig") = .rm_fun
  return(out)
}

# returns names of functions that have native methods in the 'dual' package
dual_native_funcs = function() {
  if (!requireNamespace("dual", quietly = TRUE)) return(setdiff(allowed_funcs(), names(Rmod_distr_sigs)))
  t_objs = ls(asNamespace("dual"), all.names = TRUE, pattern = "^\\.__T__")
  return(unique(sub(":.*$", "", sub("^\\.__T__", "", t_objs))))
}

# returns allowed functions with a Deriv::drule (and without native 'dual' methods) used in a vector of R code
# covers built-in distribution functions as well as user-added functions in Rmod_allowed_funcs + Deriv::drule
distr_dual_used = function(stringvec) {
  fnames   = setdiff(allowed_funcs(), dual_native_funcs())
  has_rule = vapply(fnames, function(f) !is.null(Deriv::drule[[f]]), logical(1))
  fnames   = fnames[has_rule]
  return(fnames[vapply(fnames, function(f) any(strdet(stringvec, "\\b" %+% f %+% "\\s*\\(")), logical(1))])
}

# generates (self-contained) R code that defines dual-supporting versions of allowed functions via their Deriv::drule
gen_dual_lift_code = function(fnames, envir = parent.frame()) {

  if (length(fnames) == 0) return(character(0))

  tmp_env = new.env()
  tmp_env$.Rmod_dual_lift = dual_lift

  out = c("# functions supporting dual numbers via Deriv::drule (automatic differentiation)",
          func2str(".Rmod_dual_lift", envir = tmp_env))

  lifted = 0L
  for (fname in fnames) {
    fn = get0(fname, envir = envir, mode = "function", inherits = TRUE)
    if (is.null(fn)) fn = get0(fname, envir = asNamespace("Rmod"), mode = "function", inherits = TRUE)
    if (!is.null(fn) && is.function(attr(fn, "rmod_orig"))) fn = attr(fn, "rmod_orig")
    if (!is.null(fn) && is.primitive(fn) && is.null(args(fn))) next # skip special primitives without formals

    fn_env = if (!is.null(fn) && !is.primitive(fn)) environment(fn) else NULL
    if (!is.null(fn_env) && isNamespace(fn_env) && (fname %in% getNamespaceExports(environmentName(fn_env)))) {
      fn_ref = environmentName(fn_env) %+% "::" %+% fname
    } else {
      fn_ref = fname
    }

    rules  = deparse0(as.call(c(as.name("alist"), Deriv::drule[[fname]])))
    out    = c(out, fname %+% " = .Rmod_dual_lift(" %+% fn_ref %+% ", " %+% rules %+% ")")
    lifted = lifted + 1L
  }

  if (lifted == 0L) return(character(0))
  return(c(out, ""))
}

# generates R code for functions supporting dual numbers that are used in the R code of a model (only if needed for AD)
gen_dual_lift_Rmodobj = function(Rmodobj, envir = parent.frame()) {
  if (!isTRUE(Rmodobj[["option"]][["use.ad"]]) && !isTRUE(Rmodobj[["option"]][["use.ad.calib"]])) return(character(0))
  code = c(Rmodobj[["func"]][["str"]], Rmodobj[["integrate"]][["deriv_str"]],
           unlist(Rmodobj[["eval"]][["calib_func"]]), Rmodobj[["eval"]][["ss_func"]], Rmodobj[["eval"]][["dyn_func"]])
  return(gen_dual_lift_code(distr_dual_used(code), envir = envir))
}

# +++++++++++++++++++++++++++++ macro functions ++++++++++++++++++++++++++++++ #
# put everything related to macro functions here

#' @title Parse and unwrap a macro function
#'
#' @description Show how the pre-processor unwraps a macro function.
#'
#' @param string Macro function expression as a string.
#'
#' @examples
#'
#' macrofunc_parse("@CESf(Y, K, L, scale = TFP, sharename = alpha)")
#'
#' @export
macrofunc_parse = function(string) {

  string = string |> nospaces() |> nocomments()

  # loop controls are ignored, macro functions always cover the default dimensions of the dim block
  string = strsplit(string, "\\|")[[1]]
  if (length(string) > 1) cli::cli_alert_info("Loop control in macro function {.code {string[1]}} is ignored (default dimensions are used).")

  string = string[1] |> quote_multi_args()
  string = substr(string, 2, nchar(string)) # cut away '@'
  string = as.list(as.list(parse(text = string))[[1]])
  string = unlist(lapply(string, function(x) if (is.character(x)) x else deparse1(x)))

  fname  = string[1]
  string = string[2:length(string)] # cut away 'function name'

  if (is.null(names(string))) {
    args = nospaces(string)
    opts = character(0)
  } else {
    args   = nospaces(string[names(string) == ""])
    opts   = nospaces(string[names(string) != ""])
  }

  call_args = list(args = args, opts = opts)

  # choose which function to call based on fname
  out = do.call("macrofunc_" %+% fname, call_args) |> niceeq()

  return(out)
}

# inserts Rmod macro functions (e.g. @CES, @CD)
macrofunc = function(stringvec) {

  availfunc = c("@CES", "@CD")

  outvec = NULL
  preprocvec = NULL

  for (string in stringvec) {

    macrofunc_found = FALSE

    for (func in availfunc) {
      if (strdet(string, pattern = "^\\s*" %+% func)) {
        macrofunc_found = TRUE
        break
      }
    }

    if (macrofunc_found) {
      tmp_blanks = strextr0(string, "\\s*")
      tmp_macrofunc = macrofunc_parse(string |> nospaces() |> nocomments())
      outvec = c(outvec, paste0(tmp_blanks, niceeq(tmp_macrofunc)))
      preprocvec = c(preprocvec, attr(tmp_macrofunc, "preproc"))
    } else {
      outvec = c(outvec, string)
    }

  }
  attr(outvec, "preproc") = preprocvec

  return(outvec)
}

# Cobb-Douglas is nested special case with sigX = 1, use sigX | const = ...; in
#   calib-section to remove unwanted if-branches

# demand CES split (typically used in model block)
macrofunc_CESd = function(args, opts, onlyCD = FALSE) {

  macro_name = paste0("@", if (onlyCD) "CD" else "CES", "d")

  args_name = strip_ind(args) # ignore passed indices
  if (any(args_name != unlist(strextr0(args_name, "[A-Za-z][A-Za-z1-9_]*")))) stop("Invalid arguments in @CESd macro!")

  # default options
  scale      = NULL    # scale parameter in front of CES function
  explicit_p = "T"     # export price index explicitly as own variable
  eosname    = "sig"   # elasticity of substitution prefix
  sharename  = "share" # share name prefix
  pricename  = "p"     # price name prefix
  nestCD     = "T"     # nests Cobb-Douglas with if-clause
  timeshares = "F"     # time varying share

  timeind    = "tt"    # later maybe as user input

  if (length(opts) > 0) {
    opts_names = names(opts)
    if ("scale" %in% opts_names) scale = opts["scale"]
    if ("explicit_p" %in% opts_names) explicit_p = opts["explicit_p"]
    if ("eosname" %in% opts_names) eosname = opts["eosname"]
    if ("sharename" %in% opts_names) sharename = opts["sharename"]
    if ("pricename" %in% opts_names) pricename = opts["pricename"]
    if ("nestCD" %in% opts_names) nestCD = opts["nestCD"]
    if ("timeshares" %in% opts_names) timeshares = opts["timeshares"]
  }

  inds = macrofunc_CESd_ind(args_name, opts, macro_name)

  aggr_ind = inds[["aggr_ind"]]

  index        = ind_brack(c(inds[["ind"]], timeind))
  index_notime = ind_brack(inds[["ind"]])
  aggr_index        = ind_brack(c(inds[["ind_aggr"]], timeind))
  aggr_index_notime = ind_brack(inds[["ind_aggr"]])

  explicit_p = explicit_p %in% c("T", "TRUE")
  nestCD     = nestCD %in% c("T", "TRUE")
  timeshares = timeshares %in% c("T", "TRUE")

  if (!is.null(scale)) scale = scale %+% aggr_index

  aggr_name = args_name[1]
  vars_name = args_name[2:length(args_name)]

  aggr = args[1] %+% aggr_index
  vars = args[2:length(args)] %+% index

  eos    = eosname %+% aggr_name %+% aggr_index_notime
  shares = sharename %+% vars_name %+% if (timeshares) index else index_notime
  prices = pricename %+% vars
  aggrp  = pricename %+% aggr
  aggrp_name = pricename %+% aggr_name

  if (aggr_ind) {
    reduce_ind = paste0(inds[["ind_reduce"]], collapse = ", ")
    p_ces   = paste0("sum_i(", shares, "*", prices, "^", "(1-", eos, "), ", reduce_ind, ")^(1/(1-", eos, "))")
  } else {
    p_ces   = paste0(shares, "*", prices, "^", "(1-", eos, ")", collapse = "+")
    p_ces   = paste0("(", p_ces, ")^(1/(1-", eos, "))")
  }

  var_ces = paste0(shares, "*(", ifelse(explicit_p, aggrp, p_ces), "/", prices, ")^", eos, "*", aggr, ifelse(!is.null(scale), paste0("/", scale), ""))

  if (aggr_ind) {
    p_cd    = paste0("prod_i(", prices, "^", shares, ", ", reduce_ind, ")")
  } else {
    p_cd    = paste0(prices, "^", shares, collapse = "*")
  }
  var_cd  = paste0(shares, "*(", ifelse(explicit_p, aggrp, p_cd), "/", prices, ")*", aggr, ifelse(!is.null(scale), paste0("/", scale), ""))

  if (onlyCD) {
    p_tot   = p_cd
    var_tot = var_cd
  } else if (nestCD) {
    p_tot   = paste0("if(", eos, "==1.0)", p_cd, " else ", p_ces)
    var_tot = var_ces
  } else {
    p_tot   = p_ces
    var_tot = var_ces
  }

  p_eq   = paste0(aggrp_name, ": ", aggrp, " = ", p_tot)
  var_eq = paste0(vars_name, ": ", vars, " = ", var_tot)

  return(if (explicit_p) c(var_eq, p_eq) else var_eq)
}

macrofunc_CESd_calib = function(args_name, opts, onlyCD = FALSE) {

  macro_name = paste0("@", if (onlyCD) "CD" else "CES", "d_calib")

  # default options
  eosname    = "sig"        # pre-fix
  sharename  = "share"      # pre-fix
  pricename  = "p"          # pre-fix
  splitsharename = "share"  # post-fix
  timeshares = "F"          # time varying share

  if (length(opts) > 0) {
    opts_names = names(opts)
    if ("eosname" %in% opts_names) eosname = opts["eosname"]
    if ("sharename" %in% opts_names) sharename = opts["sharename"]
    if ("pricename" %in% opts_names) pricename = opts["pricename"]
    if ("splitsharename" %in% opts_names) splitsharename = opts["splitsharename"]
    if ("timeshares" %in% opts_names) timeshares = opts["timeshares"]
  }

  inds = macrofunc_CESd_ind(args_name, opts, macro_name)

  aggr_ind   = inds[["aggr_ind"]]
  index      = ind_brack(inds[["ind"]])
  aggr_index = ind_brack(inds[["ind_aggr"]])

  timeshares = timeshares %in% c("T", "TRUE")

  aggr_name = args_name[1]

  vars = args_name[2:length(args_name)]

  vars_temp = strsplit(vars, "<-")
  vars_name = unlist(lapply(vars_temp, function(x) x[[1]]))
  vars_val = sapply(vars_temp, function(x) if (length(x) < 2) x[[1]] %+% splitsharename %+% index else exprbrack(x[[2]]), USE.NAMES = FALSE)

  eos    = eosname %+% aggr_name %+% aggr_index
  shares = sharename %+% vars_name %+% (if (timeshares) "0" else "") %+% index
  prices = pricename %+% vars_name %+% "0" %+% index # calib names

  if (aggr_ind) {
    reduce_ind = paste0(inds[["ind_reduce"]], collapse = ", ")
    # a constant target value cancels out and implies equal shares
    const_val  = (length(vars_temp[[1]]) > 1) && is_val(vars_temp[[1]][[2]])
    if (const_val) {
      tmp_shares = if (onlyCD) paste0("1/count_i(", reduce_ind, ")") else paste0(prices, "^(", eos, "-1)/sum_i(", prices, "^(", eos, "-1), ", reduce_ind, ")")
    } else {
      tmp_val    = if (onlyCD) vars_val else paste0(vars_val, "*", prices, "^(", eos, "-1)")
      tmp_shares = paste0(tmp_val, "/sum_i(", tmp_val, ", ", reduce_ind, ")")
    }
  } else {
    tmp_val    = if (onlyCD) vars_val else paste0(vars_val, "*", prices, "^(", eos, "-1)")
    tmp_shares = paste0(tmp_val, "/(", paste0(tmp_val, collapse = "+"), ")")
  }

  out = paste0(shares, "=", tmp_shares)

  return(out)
}

# index set-up of @CESd and @CESd_calib: with exactly two arguments and option `ind` the aggregator
#   aggregates over all indexed elements of the single input (except for indices in `ind_aggr`)
macrofunc_CESd_ind = function(args_name, opts, macro_name) {

  get_ind = function(x) if (is.na(x) || nchar(x) == 0) character(0) else strsplit(x, ",") |> unlist()

  ind_names      = get_ind(opts["ind"]) # only the first ind-argument is used, further ones are ignored
  ind_aggr_names = get_ind(opts["ind_aggr"])

  aggr_ind = (length(args_name) == 2) && (length(ind_names) > 0)

  if (!aggr_ind && (length(args_name) < 3)) stop(paste0("Invalid number of arguments in ", macro_name, " macro!"))

  if (length(ind_aggr_names) > 0) {
    if (!aggr_ind) stop(paste0("Option 'ind_aggr' in ", macro_name, " macro requires exactly two arguments and option 'ind'!"))
    if (!all(ind_aggr_names %in% ind_names) || all(ind_names %in% ind_aggr_names)) {
      stop(paste0("Option 'ind_aggr' in ", macro_name, " macro has to be a strict subset of option 'ind'!"))
    }
  }

  if (aggr_ind) {
    ind_aggr   = ind_names[ind_names %in% ind_aggr_names] # follow order in ind
    ind_reduce = ind_names[!(ind_names %in% ind_aggr_names)]
  } else {
    ind_aggr   = ind_names
    ind_reduce = character(0)
  }

  return(list(aggr_ind = aggr_ind, ind = ind_names, ind_aggr = ind_aggr, ind_reduce = ind_reduce))
}

# index names to index brackets, e.g. c("j", "tt") -> "[j,tt]"
ind_brack = function(ind_names) if (length(ind_names) == 0) "" else paste0("[", paste0(ind_names, collapse = ","), "]")

# CES function including marginal products (typically used in func block)
macrofunc_CESf = function(args, opts, onlyCD = FALSE) {

  if (length(args) < 3) stop(paste0("Invalid number of arguments in @", if (onlyCD) "CD" else "CES", "f macro!"))

  args_name = strip_ind(args)
  if (any(args_name != unlist(strextr0(args_name, "[A-Za-z][A-Za-z1-9_]*")))) stop("Invalid arguments in @CESf macro!")

  # default options
  scale      = NULL
  partials   = "T"
  eosname    = "sig"
  sharename  = "share"
  nestCD     = "T"
  timeshares = "F"     # time varying share
  noalias    = "F"
  ind        = character(0)
  timeind    = "tt-1,tt,tt+1" # later maybe as user input

  if (length(opts) > 0) {
    opts_names = names(opts)
    if ("scale" %in% opts_names) scale = opts["scale"]
    if ("partials" %in% opts_names) partials = opts["partials"]
    if ("eosname" %in% opts_names) eosname = opts["eosname"]
    if ("sharename" %in% opts_names) sharename = opts["sharename"]
    if ("nestCD" %in% opts_names) nestCD = opts["nestCD"]
    if ("timeshares" %in% opts_names) timeshares = opts["timeshares"]
    if ("noalias" %in% opts_names) noalias = opts["noalias"]
    if ("ind" %in% opts_names) ind = unique(opts[opts_names == "ind"]) # multiple ind-arguments create alternative index versions in preproc
  }

  ind     = ind[nchar(ind) > 0]
  use_ind = length(ind) > 0

  timeind_names = if (is.null(timeind) || nchar(timeind) == 0) character(0) else strsplit(timeind, ",") |> unlist()

  # one set of (escaped) index strings per index version
  index_list = lapply(if (use_ind) ind else list(NULL), function(ind_x) {
    ind_names = if (is.null(ind_x)) character(0) else strsplit(ind_x, ",") |> unlist()
    if (length(ind_names) == 0) {
      index_notime = paste0("[", timeind_names, "]")
      index = c("0", index_notime)
    } else {
      index_notime = paste0("[", paste0(ind_names, collapse = ","), "]")
      index = paste0("0", index_notime)
      index = c(index, paste0("[", paste0(ind_names, collapse = ","), ",", timeind_names, "]"))
    }
    return(list(index        = paste0(strrepl(index, ",", "\\\\,"), collapse = ", "),
                index_notime = paste0(strrepl(index_notime, ",", "\\\\,"), collapse = ", ")))
  })

  partials   = partials %in% c("T", "TRUE")
  nestCD     = nestCD %in% c("T", "TRUE")
  timeshares = timeshares %in% c("T", "TRUE")
  noalias    = noalias %in% c("T", "TRUE")

  aggr_name = args_name[1]
  vars_name = args_name[2:length(args_name)]

  aggr = args[1]
  vars = args[2:length(args)]

  eos    = eosname %+% aggr_name
  shares = sharename %+% vars_name
  vars_name_main = vars_name
  if (!is.null(scale)) vars_name = c(scale, vars_name) # scale is inserted as FIRST argument

  if (timeshares) {
    s_name = c(vars_name, shares)
    z_name = if (use_ind && !onlyCD) eos else character(0)
  } else {
    s_name = vars_name
    z_name = if (use_ind) c(shares, if (!onlyCD) eos else NULL) else character(0)
  }

  f_cd2  = paste0(shares, "^", shares, collapse = "*")
  f_cd   = paste0(vars, "^", shares, collapse = "*")
  f_cd   = paste0(ifelse(!is.null(scale), paste0(scale, "*"), ""), f_cd, "/(", f_cd2, ")")

  f_ces = paste0(shares, "^(1/", eos, ")*", vars, "^((", eos, "-1)/", eos, ")", collapse = "+")
  f_ces = paste0(ifelse(!is.null(scale), paste0(scale, "*"), ""), "(", f_ces, ")^(", eos, "/(", eos, "-1))")

  if (onlyCD) {
    f_tot = f_cd
  } else if (nestCD) {
    f_tot = paste0("if(", eos, "==1.0)", f_cd, " else ", f_ces)
  } else {
    f_tot = f_ces
  }

  f_eq = paste0(aggr_name, "=function(",
    paste0(c(s_name, z_name), collapse = ", "), ")", f_tot)

  if (partials) {
    partial_eq = paste0(aggr_name, "_", vars_name_main, "=partial(", aggr_name, ",", vars_name_main, ")")
  }

  out = if (partials) c(f_eq, partial_eq) else f_eq

  if (!noalias) {
    # separate preproc string per index version, as loop controls @s and @z form a cartesian product
    preproc = vapply(index_list, function(idx) {
      paste0(aggr_name, "@x@s = ", aggr_name, "@x(", paste0(s_name, "@s", collapse = ", "),
        if (length(z_name) > 0) paste0(", ", paste0(z_name, "@z", collapse = ", ")) else NULL,
        ") | @s = ", idx[["index"]],
        if (length(z_name) > 0) paste0(" | @z = ", idx[["index_notime"]]) else NULL,
        " | @x = , ", paste0("_", vars_name_main, collapse = ", "))
    }, character(1))
  } else {
    preproc = NULL
  }

  attr(out, "preproc") = preproc

  return(out)
}

macrofunc_CESf_calib = function(args_name, opts, onlyCD = FALSE) {

  if (length(args_name) < 3) stop(paste0("Invalid number of arguments in @", if (onlyCD) "CD" else "CES", "f_calib macro!"))

  # default options
  scale        = NULL
  eosname      = "sig"      # pre-fix
  sharename    = "share"    # pre-fix
  incsharename = "incshare" # pre-fix
  targetname   = "_target"  # post-fix
  timeshares   = "F"        # time varying share
  aggtarget    = "F"        # construct target for aggregator variable
  ind          = NULL

  if (length(opts) > 0) {
    opts_names = names(opts)
    if ("scale" %in% opts_names) scale = opts["scale"]
    if ("eosname" %in% opts_names) eosname = opts["eosname"]
    if ("sharename" %in% opts_names) sharename = opts["sharename"]
    if ("incsharename" %in% opts_names) incsharename = opts["incsharename"]
    if ("targetname" %in% opts_names) targetname = opts["targetname"]
    if ("timeshares" %in% opts_names) timeshares = opts["timeshares"]
    if ("aggtarget" %in% opts_names) aggtarget = opts["aggtarget"]
    if ("ind" %in% opts_names) ind = opts["ind"] # only the first ind-argument is used, further ones are ignored
  }

  ind_names  = if (is.null(ind) || nchar(ind) == 0) character(0) else strsplit(ind, ",") |> unlist()
  index      = if (length(ind_names) == 0) "" else paste0("[", paste0(ind_names, collapse = ","), "]")

  timeshares = timeshares %in% c("T", "TRUE")
  aggtarget  = aggtarget %in% c("T", "TRUE")

  aggr_name = args_name[1]

  vars = args_name[2:length(args_name)]

  vars_temp = strsplit(vars, "<-")

  vars_name = unlist(lapply(vars_temp, function(x) x[[1]]))
  vars_val = sapply(vars_temp, function(x) if (length(x) < 2) (incsharename %+% x[[1]] %+% index) else exprbrack(x[[2]]), USE.NAMES = FALSE)

  eos       = eosname %+% aggr_name %+% index
  shares    = sharename %+% vars_name %+% (if (timeshares) "0" else "") %+% index
  targets   = vars_name %+% targetname %+% index # post-fix

  if (!is.null(scale)) scale     = scale %+% "0" %+% index

  if (!onlyCD) {
    out = "tmpCES_" %+% aggr_name %+% " := " %+% paste0(vars_val, "^", eos, " * ", targets, "^(1-", eos, ")", collapse = " + ")
    out = c(out, shares %+% " = " %+% paste0(vars_val, "^", eos, " * ", targets, "^(1-", eos, ") / tmpCES_", aggr_name))
  } else {
    out = "tmpCD_" %+% aggr_name %+% " := " %+% paste0(vars_val, collapse = " + ")
    out = c(out, shares %+% " = " %+% paste0(vars_val, " / tmpCD_", aggr_name))
  }

  if (aggtarget) {
      if (!onlyCD) {
        f_temp = paste0(shares, "^(1/", eos, ")*", targets, "^((", eos, "-1)/", eos, ")", collapse = "+")
        f_temp = paste0("(", f_temp, ")^(", eos, "/(", eos, "-1))")
      } else {
        f_temp = paste0(paste0(targets, "^", shares), collapse = "*")
      }
    if (!is.null(scale)) f_temp = paste0(scale, " * ", f_temp)
    out = c(out, aggr_name %+% targetname %+% index %+% ":=" %+% f_temp)
  }

  return(out)
}

# Cobb-Douglas specializations
macrofunc_CDd = function(args, opts) macrofunc_CESd(args, opts, TRUE)
macrofunc_CDf = function(args, opts) macrofunc_CESf(args, opts, TRUE)
macrofunc_CDd_calib = function(args_name, opts) macrofunc_CESd_calib(args_name, opts, TRUE)
macrofunc_CDf_calib = function(args_name, opts) macrofunc_CESf_calib(args_name, opts, TRUE)

# wraps named vector arguments in double quotes
quote_multi_args = function(x) {

  open  = regexpr("(", x, fixed = TRUE)
  close = max(gregexpr(")", x, fixed = TRUE)[[1]])

  pre  = substr(x, 1, open)
  body = substr(x, open + 1, close - 1)
  post = substr(x, close, nchar(x))

  pieces   = strsplit(body, ",", fixed = TRUE)[[1]]
  pat      = "^[A-Za-z.][A-Za-z0-9._]*="
  is_named = grepl(pat, pieces)

  new_arg = is_named | cumsum(is_named) == 0
  grp     = cumsum(new_arg)

  args = vapply(split(pieces, grp), function(p) {
    if (length(p) == 1) return(p)
    head = regmatches(p[1], regexpr(pat, p[1]))
    val  = paste(c(sub(pat, "", p[1]), p[-1]), collapse = ",")
    val  = gsub('"', '\\\\"', val)
    paste0(head, '"', val, '"')
  }, character(1))

  paste0(pre, paste(args, collapse = ","), post)
}
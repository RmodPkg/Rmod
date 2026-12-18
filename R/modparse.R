# +++++++++++++++++++++++++ model parsing functions ++++++++++++++++++++++++++ #
# put functions related to parsing the Rmod file (in alphabetical order) here

# generate additional parameters as function arguments in func functions for full_str
addparamargs = function(stringvec, myparams, nounusedparam = TRUE) {

  n = length(stringvec)
  if (n == 0) return(NULL)

  mynames = getlhs(stringvec)
  if (length(myparams) == 0) {
    out = rep("", length(mynames))
    names(out) = mynames
    return(out)
  }

  out = rep(list(character(0)), n)
  nested_calls = matrix(FALSE, length(stringvec), length(stringvec))

  for (ii in seq_along(stringvec)) {
    if (mathdet(stringvec[ii], "function")) {
      temp_args = unlist(strsplit(strextr0(stringvec[ii], "(?<=function\\()[A-Za-z0-9_,\\s*]*(?=\\))"), ",", fixed = TRUE)) |> nospaces()
      myparams_ = myparams
      if (nounusedparam) {
        myparams_used = mstrdet(stringvec[ii], paste0("\\b", myparams, "\\b"))
        myparams_ = myparams[myparams_used]
      }
      out[[ii]] = myparams_ |> setdiff(temp_args)

      for (jj in seq_along(mynames)[-ii]) {
        if (strdet(stringvec[ii], "\\b" %+% mynames[jj] %+% "\\b")) nested_calls[ii, jj] = TRUE
      }
    }
  }

  nested_calls = transitive_closure(nested_calls)

  if (any(diag(nested_calls))) {
    cli::cli_alert_danger("Circular references found in user functions."); stop0("logic")
  }

  for (ii in seq_along(out)) {
    out[[ii]] = unique(c(out[[ii]], unlist(out[which(nested_calls[ii,])])))
  }

  for (ii in seq_along(stringvec)) {
    if (mathdet(stringvec[ii], "partial")) {
      temp_def = strextr0(stringvec[ii], "(?<=partial\\()[A-Za-z][A-Za-z0-9_]*")
      out[[ii]] = out[[which(temp_def == mynames)]]
    }
  }

  out = lapply(out, paste0, collapse = ", ") |> unlist()
  out[nchar(out) > 0] = paste0(out[nchar(out) > 0], ", ")

  names(out) = mynames
  return(out)
}

# replaces aux variables in model equations using auxtable object
auxrepl = function(stringvec, auxtable) {

  while (!is.null(auxtable)) {

    auxnames  = auxtable[1, "name"]
    auxnames  = paste0("\\b", auxnames, "\\b")
    auxnames  = mathrepl(auxnames, "[", "\\[")
    auxnames  = mathrepl(auxnames, "+", "\\+")
    auxnames  = mathrepl(auxnames, "-", "\\-")
    auxnames  = mathrepl(auxnames, "]\\b", "\\]")

    stringvec = strrepl(stringvec, auxnames, exprbrack(auxtable[1, "def"]))

    stringvec = stringvec[-auxtable[1, "pos"]]
    auxtable  = getauxtable(stringvec)

  }

  return(stringvec)
}

# convert a bounds data frame to calib names
bounds2calib = function(bounds, keys, col_name = "calib_name") {

  calib_bounds          = bounds
  calib_bounds$var      = keys[[col_name]][match(calib_bounds$var, keys$ss_name)]
  calib_bounds$slack.eq = keys[[col_name]][match(calib_bounds$slack.eq, keys$ss_name)]

  return(calib_bounds)
}

# converts model equations into steady state model equation stringvec
ceq_model = function(stringvec, type) {

  if (!(type %in% c("ss", "calib"))) stop("Type has to be 'ss' or 'calib'!") # this can only be triggered by manual call

  stringvec = strrepl(stringvec, "\\btend\\b", "tt")

  if (type == "ss") {
    stringvec = strrepl(stringvec, "\\btt\\s*(\\+|-)\\s*[0-9]*", "tt")
  }

  if (type == "calib") {

    temp_wordind = getnames(stringvec, include_index = TRUE)[, "name"]
    tt_occurrence = temp_wordind == "tt"
    if (any(tt_occurrence)) {
      temp_wordind = c(temp_wordind[-which(tt_occurrence)], "tt") # replace tt only in the end
    }

    for (ii in seq_along(temp_wordind)) {
      if (strdet(temp_wordind[ii], "\\[.*\\btt\\b")) {
        temp_name  = split_name_ind(temp_wordind[ii])[, "name"]
        temp_index = split_name_ind(temp_wordind[ii])[, "index"]
        temp_repl  = temp_name %+% "0" %+% strrepl0(temp_index, ",?\\s*tt\\s*[\\+\\-]*\\s*[0-9]*\\]", "\\]")
        stringvec  = strrepl(stringvec, "\\b" %+% escape_regex(temp_wordind[ii]), temp_repl)
      }
    }
    stringvec = mathrepl(stringvec, "[]", "")
  }

  return(stringvec)
}

# checks if names are already blocked in R, do not match C++ keywords
checkblockednames = function(stringvec, block_masked = TRUE) {

  Cpp_keywords    = Cpp_resources[["keywords"]]
  Cpp_macros      = c("EIGEN", "^M_", "RCPP", "ARMA", "TBB", "MKL", "OMP", "CUDA", "BOOST", "DEBUG", "NDEBUG", "^Rmod_int__", "^Rmod_df__")
  R_more_keywords = c("TRUE", "FALSE")
  Rmod_keywords   = c("model", "dim", "calib", "run", "option", "func", "preproc", "startguess", "tend", "end",
                      "partial", "integrate", "const", "Rmodctrl", "Rmodfunc", reduce_funcs())

  # check against blocked keywords (exact match)
  blocked = sapply(stringvec, function(x) x %in% R_more_keywords || x %in% Cpp_keywords || x %in% Rmod_keywords)

  # check against blocked keywords (regex)
  blocked = blocked | sapply(Cpp_macros, function(x) strdet(stringvec, x)) |> apply(1, any)

  # check against available names in base R and loaded packages (excluding user space)
  masked = sapply(stringvec, function(x) exists(x, envir = as.environment(search()[2]))) # ignores .GlobalEnv

  if (block_masked) {
    blocked = blocked | masked
    masked[] = FALSE
  }

  return(list("blocked" = blocked, "masked" = masked))
}

# adds current working directory or examples folder if only filename is given
cleanfilename = function(myfile, useRmodexm = TRUE) {

  if (dirname(myfile) != ".") return(myfile)

  myfile_wd  = file.path(getwd(), myfile)

  if (useRmodexm) {
    myfile_exm = file.path(system.file(package = "Rmod"), "examples", myfile)
    if (!file.exists(myfile_wd) && file.exists(myfile_exm)) return(myfile_exm)
  }

  return(myfile_wd)
}

# used in preproc block: removes comments and empty lines, trims whitespaces, joins lines with "\ " escape
cleanBlock = function(stringvec) {

  if (is.null(stringvec)) return(NULL)

  stringvec = stringvec |> nocomments() |> strsplit(";") |> unlist() |> trimws() |> noemptylines()
  ends_with_escape = strdet(stringvec, "\\\\$")

  # join escaped lines "\"
  nn = length(stringvec)
  mm = sum(ends_with_escape)

  if (mm > 0) {
    stringvec = strrepl(stringvec, "\\\\$", "")
    ends_with_escape[nn] = FALSE

    if (nn >= 2) {
      for (i in nn:2) {
        if (ends_with_escape[i-1]) {
          stringvec[i-1] = paste(stringvec[i-1], stringvec[i])
          stringvec[i] = ""
        }
      }
    }
  }
  return(stringvec |> noemptylines())
}

# cleans *.Rmod from empty lines, comments, tabs, trailing/leading spaces, etc.
cleanRmod = function(instring, cpp = FALSE) {

  comment  = "#"
  if (cpp) comment = "//"

  instring = mathrepl(instring, "\t", " ")                     # replace tabs with single spaces

  instring = instring[!strdet(instring, "^" %+% comment)]      # remove comment lines
  instring = instring[instring != ""]                          # remove empty lines

  instring = strrepl(instring, comment %+% "(.*)", "")         # remove comments
  instring = trimws(instring)                                  # trims leading and trailing spaces

  instring = instring[instring != ""]           # remove empty lines (again)
  return(instring)
}

# cleans *.Rmod from comments and tabs preserving line and column numbers
cleanRmod0 = function(instring, cpp = FALSE) {

  comment  = "#"
  if (cpp) comment = "//"

  instring = mathrepl(instring, "\t", " ")      # replace tabs with single spaces

  instring = strrepl(instring, comment %+% "(.*)", "")

  return(instring)
}

# take derivative of an expression as string and give result as a list: [[1]] = derivative as string and [[2]] is vector of strings with temporary terms
Derivstr = function(fstring, argstr, cache.exp = TRUE, cache_Deriv = NULL, hashfuncstr, env, drule = Deriv::drule) {

  use_cache_Deriv = !is.null(cache_Deriv)

  # compute hash code
  if (use_cache_Deriv) hashcode = paste0("hash_", md5(paste0(fstring, " wrt ", argstr, " userfunc ", hashfuncstr)))

  if (!use_cache_Deriv || !exists(hashcode, envir = cache_Deriv)) {

    # take the derivative (derivative rules without derivative throw a "Rmod_noderiv" error, see .onLoad())
    temp = Deriv_noderiv(fstring, argstr, cache.exp = cache.exp, env = env, drule = drule)

    # remove curly brackets
    temp = strrepl(temp, "\\{", "")
    temp = strrepl(temp, "\\}", "")

    # split into string vector
    temp = strsplit(temp, ";", fixed = TRUE)[[1]]

    # remove spaces and empty lines
    temp = trimws(temp)
    temp = temp[temp != ""]

    # replace left assignment operators
    temp = mathrepl(temp, "<-", "=")

    # get rid of argument names (run everything through the R-parser)
    temp = niceeq(temp)

    # find temporary terms
    where_assign  = strdet(temp, "(?<!=)=(?!=)") # only '=' but not '=='

    derivat    = temp[!where_assign]
    temp_terms = temp[where_assign]

    terms = NULL

    # if there are temporary terms
    if (sum(where_assign) > 0) {

      nn    = length(temp_terms)
      name  = rep(NA, nn)
      value = rep(NA, nn)

      for (ii in 1:nn) {
        temp_ = strsplit(temp_terms[ii], "(?<!=)=(?!=)", perl = TRUE)[[1]]
        name[ii]  = temp_[1]
        value[ii] = temp_[2]
      }
      terms = data.frame("name" = trimws(name), "value" = trimws(value))
    }

    out = list("derivat" = derivat, "terms" = terms)

    if (use_cache_Deriv) assign(hashcode, out, envir = cache_Deriv)

  } else {
    out = get(hashcode, envir = cache_Deriv)
  }

  return(out)
}

# simplify string vector of math expressions
eq_simplify = function(stringvec) {
  for (i in seq_along(stringvec)) {
    stringvec[i] = safe_simplify(stringvec[i]) |> niceeq()
  }
  return(stringvec)
}

# extract unique indices from a stringvec (excluding "tt" and "tend")
#   NOTE: index names can only consist of small ASCII letters [a-z]
extract_ind = function(stringvec) sapply(stringvec, extract_ind_, simplify = FALSE)

extract_ind_ = function(string) {
  temp = unlist(strextr(string, "(?<=\\[)[^]]*(?=\\])"))
  if (length(temp) == 0) return(character(0))
  out  = unlist(strextr(temp, "[a-z]+"))
  out  = setdiff(out, c("tt", "tend"))
  if (length(out) == 0) return(character(0))
  return(out)
}

# convert full (with extended parameter inputs) model equations back to normal form
full2normdef = function(stringvec, myaddparamargs) {

  mynames = names(myaddparamargs)

  for (ii in seq_along(myaddparamargs)) {
    if (nchar(myaddparamargs[ii]) > 0) {
      stringvec = strrepl(stringvec, "\\b" %+% mynames[ii] %+% "\\(" %+% myaddparamargs[ii], mynames[ii] %+% "\\(")
    }
  }

  return(stringvec)
}

# generate Rmod control object
genRmodctrl = function(Rmodobj) {

  out = list()

  # starting guesses for calib and ss
  out$guess$x0calib = list()

  for (i in seq_along(Rmodobj$calib$partinfo)) {
    colind = Rmodobj$calib$partinfo[[i]]$colind
    out$guess$x0calib[[i]] = Rmodobj$calib$guess[colind, "value"]           # evaluated
    names(out$guess$x0calib[[i]]) = Rmodobj$calib$guess[colind, "name"]
  }

  out$guess$x0ss    = Rmodobj$vars$ss_namecode[, "calib_name"] # unevaluated

  # bounds
  if (nrow(Rmodobj$vars$bounds) > 0) {

    out$bounds$ss               = cbind(Rmodobj$vars$bounds[, 1:4], "slack.oth" = (Rmodobj$vars$bounds[, 1] != Rmodobj$vars$bounds[, 2]))
    out$bounds$ss[, "var"]      = match(Rmodobj$vars$bounds[, "var"], Rmodobj$vars$ss_namecode[, "ss_name"])
    out$bounds$ss[, "slack.eq"] = Rmodobj$vars$ss_equvar[out$bounds$ss[, "slack.eq"]]

    if (Rmodobj$model$is_dynamic) out$dynsolve$bounds        = rbind(out$bounds$ss[Rmodobj$vars$bounds[, "is.predet"] == FALSE, ], out$bounds$ss[Rmodobj$vars$bounds[, "is.predet"] == TRUE, ])

    temp_calib_guesses         = rennamecode(Rmodobj$calib$unknowns, Rmodobj$vars$calib_namecode, FALSE)
    temp_bounds_calib          = cbind(Rmodobj$vars$bounds[, 1:4], "slack.oth" = (Rmodobj$vars$bounds[, "var"] != Rmodobj$vars$bounds[, "slack.eq"]))
    temp_bounds_calib          = bounds2calib(temp_bounds_calib, Rmodobj$vars$names_unrolled)

    empty_df         = data.frame("var" = integer(0), "slack.eq" = integer(0), "min" = numeric(0), "max" = numeric(0), "slack.oth" = logical(0))
    out$bounds$calib = list()

    # partition calib bounds
    for (i in seq_along(Rmodobj$calib$partinfo)) {
      rows = Rmodobj$calib$eq_names_unrolled[Rmodobj$calib$partinfo[[i]]$rowind]
      cols = Rmodobj$calib$unknowns_raw[Rmodobj$calib$partinfo[[i]]$colind]

      calib_bounds_i = temp_bounds_calib[match(intersect(temp_bounds_calib[, "var"], cols), temp_bounds_calib$var),]
      if (nrow(calib_bounds_i) > 0) {

        # replace eq/var names with index
        calib_bounds_i[, "var"] = match(calib_bounds_i[, "var"], cols)
        calib_bounds_i[, "slack.eq"] = match(calib_bounds_i[, "slack.eq"], rows)
      } else {
        calib_bounds_i = empty_df
      }

      if (any(is.na(calib_bounds_i))) stop("Unexpected 'NA' value in partitioned calibration boundary information.") # This should never throw

      out$bounds$calib[[i]] = calib_bounds_i
    }

  }

  out$funcnames           = c(Rmodobj[["func"]][["names"]], Rmodobj[["integrate"]][["internal_funcs"]])
  out$varnames            = Rmodobj$vars$namecode[, "name"]

  # names of all (potentially) time-dependent variables/params for fillafter
  temp_fillaftervars      = c(Rmodobj$params$namecode[, "name"], Rmodobj$vars$namecode[, "name"])
  temp_fillaftervars      = temp_fillaftervars[strdet(temp_fillaftervars, "\\btt\\b")] # filter only time dependent variables/parameters
  out$fillaftervars       = unique(strrepl(temp_fillaftervars, "\\btt\\s*[\\+-]\\s*[0-9]*\\]", "tt\\]")) # kick out leads and lags

  out$use.ad              = Rmodobj$option$use.ad
  out$tend                = Rmodobj$model$tend

  if (Rmodobj$model$is_dynamic) {

    out$is_dynamic = TRUE

    # variable names for dyncollect
    out$dyncollect$vars      = Rmodobj$vars$names_unrolled[, "ss_name"]
    out$dyncollect$vars0     = Rmodobj$vars$names_unrolled[, "calib_name"]
    out$dyncollect$pvars     = Rmodobj$vars$attrib[, "name"]
    out$dyncollect$pvars0    = Rmodobj$vars$attrib[, "calib_name"]
    out$dyncollect$exovars   = Rmodobj$params$timedep
    out$dyncollect$exovars0  = Rmodobj$params$timedep0
    out$dyncollect$exopvars  = Rmodobj$params$attrib[, "name"] |> setdiff(Rmodobj$params$nontimedep)
    out$dyncollect$exopvars0 = Rmodobj$params$attrib[, "calib_name"] |> setdiff(Rmodobj$params$nontimedep)
    out$dyncollect$params    = Rmodobj$params$nontimedep

    # inputs for dynsolve (offsets and size integers, etc.)
    leadlags = unique(unlist(Rmodobj$vars$attrib[, "leadslags"]))

    out$dynsolve$ind        = Rmodobj$vars$namecode[, "dynindex"]
    out$dynsolve$ind_zero   = Rmodobj$eval$dyn_ind_zero

    out$dynsolve$nendo      = length(out$dyncollect$vars)
    out$dynsolve$nvar       = length(out$dynsolve$ind)
    out$dynsolve$nlag       = abs(min(leadlags))
    out$dynsolve$nlead      = max(leadlags)
    out$dynsolve$npredet    = Rmodobj$predets$npredet

    nzpos = Rmodobj$eval$dyn_nzpos

    out$dynsolve$nzpos      = nzpos
    out$dynsolve$nz         = if (length(nzpos) == 0) integer(0) else nrow(nzpos)

    # structure of the linearized system (used by linsys() and checkBK())
    out$dynsolve$lin        = genlinstruct(out)

  } else {
    out$is_dynamic = FALSE
  }

  return(out)
}

# generate full func-functions (with all parameters as arguments)
gendeffull = function(mydefobj) {

  stringvec    = mydefobj$str
  addparamargs = mydefobj$addparamargs

  if (length(stringvec) == 0) return(NULL)

  for (ii in seq_along(stringvec)) {
    if (mathdet(stringvec[ii], "function")) {
      stringvec[ii] = strrepl0(stringvec[ii], "function\\(", "function\\(" %+% addparamargs[ii])
    }
  }

  func_names = names(addparamargs)
  for (ii in seq_along(addparamargs)) {
    if (nchar(addparamargs[ii]) > 0) {
      stringvec = strrepl(stringvec,
                          "\\b" %+% func_names[ii] %+% "\\(",
                          func_names[ii] %+% "(" %+% mathrepl(addparamargs[ii], ",", ", "))
    }
  }

  return(stringvec)
}

# generate full model equations (use full func-functions with all parameters as arguments)
genmodelfull = function(stringvec, mydefobj) {

  addparamargs = mydefobj$addparamargs
  mydefs       = mydefobj$names

  if (length(stringvec) == 0) return(NULL)

  for (ii in seq_along(stringvec)) {
    for (jj in seq_along(mydefs)) {
      stringvec[ii] = strrepl(stringvec[ii], "\\b" %+% mydefs[jj] %+% "\\(", mydefs[jj] %+% "\\(" %+% addparamargs[jj])
    }
  }
  return(stringvec)
}

# returns a data frame of attributes of variables/parameters (name, dimension, index, lead/lag)
getattrib = function(stringvec, modelstring, dimsobj) {

  out  = NULL

  words_w_index  = getnames(modelstring, include_index = TRUE)[, "name"]
  words_wo_index = strip_ind(words_w_index)

  for (i in seq_along(stringvec)) {
    var_w_index = words_w_index[words_wo_index == stringvec[i]]

    mydim = NULL; myleads = NULL; myind = NULL; myindfirst = NULL
    if (length(var_w_index) > 0) {
      for (j in seq_along(var_w_index)) {
        temp_ind   = split_name_ind(var_w_index[j])[1, "index"]
        mydim      = c(mydim, getdimfromind(temp_ind))
        if (strdet(temp_ind, "\\btt\\s*\\]")) {
          temp_lead = 0
          myindfirst = c(myindfirst, strextr0(temp_ind, "(?<=\\[)[A-Za-z0-9_,\\+\\-\\s]*(?=tt)"))
        } else if (strdet(temp_ind, "\\btt\\b")) {
          temp_lead = eval(parse(text = strextr0(temp_ind, "(?<=tt)\\s*(\\+|-)*\\s*[0-9]*")))
          myindfirst = c(myindfirst, strextr0(temp_ind, "(?<=\\[)[A-Za-z0-9_,\\+\\-\\s]*(?=tt)"))
        } else {
          temp_lead = 0
          myindfirst = c(myindfirst, strextr0(temp_ind, "(?<=\\[)[A-Za-z0-9_,\\+\\-\\s]*(?=\\])"))
        }
        myleads    = c(myleads, temp_lead)
      }
    } else {
      mydim = 0; myleads = 0; myind = NULL; myindfirst = NA
    }

    mydim   = unique(mydim)
    if (length(mydim) > 1) stoperr("logic", "Inconsistent dimension declaration of variable/parameter: {fmtlin(stringvec[i])}")
    myleads[is.na(myleads)] = 0
    myorder = order(match(myindfirst, unique(myindfirst)), myleads)
    for (k in myorder) {
      if (is.na(myindfirst[k])) {
        temp_ind2 = ""
      } else if (strdet(myindfirst[k], ",\\s*$") || myindfirst[k] == "") {
        temp_ind2 = paste0("[", myindfirst[k], "tt", ind2char(myleads[k]), "]")
      } else {
        temp_ind2 = paste0("[", myindfirst[k], "]")
      }
      myind = c(myind, temp_ind2)
    }
    myind   = unique(myind)
    myleads = sortN(unique(myleads))

    if (any(strdet(myind, "\\btt\\b"))) mytime = TRUE else mytime = FALSE
    if (mytime) {
      mycalib_name  = stringvec[i] %+% "0"
      if (mydim == 1) {
        mycalib_ind = rep("", length(myind))
        myss_ind    = rep("[tt]", length(myind))
      } else {
        mycalib_ind = strrepl(myind, ",*\\s*tt\\s*(\\+|-)*\\s*[0-9]*", "")
        mycalib_ind = mathrepl(mycalib_ind, "[]", "")
        myss_ind    = strrepl(myind, "(?<=tt)\\s*(\\+|-)*\\s*[0-9]*", "")
      }
    } else {
      mycalib_name = stringvec[i]
      mycalib_ind  = myind[1] # this should always just have one element (error should be caught before)
      myss_ind     = myind[1] # this should always just have one element (error should be caught before)
    }

    out = rbind(out, data.frame(name = stringvec[i],
                                dim = as.integer(mydim),
                                time = mytime,
                                index = I(list(myind)),
                                leadslags = I(list(as.integer(myleads))),
                                ss_index = I(list(myss_ind)),
                                calib_name = mycalib_name,
                                calib_index = I(list(mycalib_ind))))
  }
  return(out)
}

getpelems = function(attribobj, dimsobj) {

  if (is.null(attribobj)) {
    return(data.frame("name" = character(0),
                      "pelems" = integer(0),
                      "dims" = integer(0),
                      "time" = logical(0),
                      "calib_name" = character(0)))
  }

  pelems = rep(1, nrow(attribobj))
  dims   = list()

  for (i in seq_len(nrow(attribobj))) {
    tmp_index = attribobj[i, "index"] |> unlist()
    tmp_num_ind = getnumind(tmp_index)
    if (!is.null(attr(tmp_num_ind, "err"))) {
      stoperr("logic", "Variable {attribobj[i, 'name']}: {attr(tmp_num_ind, 'err')}")
    }

    tmp_dims = getposdims(tmp_index, dimsobj)
    if (!is.null(attr(tmp_dims, "err"))) {
      stoperr("logic", "Variable {attribobj[i, 'name']}: {attr(tmp_dims, 'err')}")
    }

    if (length(tmp_dims) > 0) {
      dims[[i]] = tmp_dims
      pelems[i] = prod(tmp_dims)
    } else {
      dims[[i]] = 0
    }
  }

  return(data.frame("name" = attribobj[, "name"],
                    "pelems" = pelems,
                    "dims" = I(dims),
                    "time" = attribobj[, "time"],
                    "calib_name" = attribobj[, "calib_name"]))
}

getnumind = function(stringvec) {

  out = stringvec |> strip_index_brack() |> strsplit("\\s*,\\s*")
  out_lens = sapply(out, length)
  if (length(unique(out_lens)) != 1) {
    return(structure(NA, "err" = "Inconsistent dimension declaration!"))
  }

  tt_ind_pos = lapply(out, function(x) which(strdet(x, pattern = "\\b(tt|tend)\\b")))
  tt_ind_pos_lens = sapply(tt_ind_pos, length)
  if (!(all(tt_ind_pos_lens == 1) || all(tt_ind_pos_lens == 0))) {
    return(structure(NA, "err" = "Inconsistent time index usage!"))
  }
  if (all(tt_ind_pos_lens == 1) && (length(unique(tt_ind_pos |> unlist())) != 1)) {
    return(structure(NA, "err" = "Inconsistent time index position!"))
  }

  if (all(tt_ind_pos_lens == 1)) {
    out = mapply(function(x, i) x[-i], out, tt_ind_pos, SIMPLIFY = FALSE)
  }

  out = do.call(rbind, out)
  suppressWarnings({storage.mode(out) = "numeric"})

  out[is.na(out)] = 1

  return(structure(apply(out, 2, max), "err" = NULL))
}

# dimension of each index position (without time index) of a variable/parameter based on all its index usages
# - named indices (e.g. i and j) used at the same position must have the same dimension
# - numeric indices must not exceed the dimension of the named indices used at the same position
getposdims = function(stringvec, dimsobj) {

  indname  = dimsobj[, "name"]
  indvalue = dimsobj[, "value"]

  pos = stringvec |> strip_index_brack() |> unname() |> strsplit("\\s*,\\s*") |> lapply(function(x) trimws(x)[!strdet(x, "\\b(tt|tend)\\b")])
  pos = do.call(rbind, pos) # consistent number of positions is checked in getnumind()

  out = rep(NA_real_, ncol(pos))
  for (k in seq_along(out)) {
    entries  = unique(pos[, k])
    words    = vapply(entries, function(x) as.character(strextr0(x, "[A-Za-z_][A-Za-z0-9_]*")), character(1), USE.NAMES = FALSE)
    named    = unique(words[!is.na(words)])
    nums     = suppressWarnings(as.numeric(entries[is.na(words)]))
    nums[is.na(nums)] = 1

    if (length(named) > 0) {
      sizes = indvalue[match(named, indname)]
      if (anyNA(sizes)) next # undeclared index
      if (length(unique(sizes)) > 1) {
        return(structure(NA, "err" = paste0("Indices used at index position ", k, " have different dimensions (",
                                            paste0(named, " = ", sizes, collapse = ", "), ")!")))
      }
      if (any(nums > sizes[1])) {
        return(structure(NA, "err" = paste0("Numeric index ", max(nums), " at index position ", k, " exceeds dimension of index ",
                                            named[1], " (", sizes[1], ")!")))
      }
      out[k] = sizes[1]
    } else {
      out[k] = max(nums)
    }
  }

  return(out)
}

# get all names of objects used in a model
getallnames = function(Rmodobj) {

  # all variables and parameter names (dynamic, steady state and replacement names)
  allnames  = unique(as.vector(as.matrix(rbind(Rmodobj$vars$namecode, Rmodobj$params$namecode)[, c("code", "calib_name", "ss_name")])))

  # all calib-only parameter names (incl. replacement names in calibration functions)
  calib_only_namecode = Rmodobj$params$calib_namecode
  if (NROW(calib_only_namecode) > 0) {
    calib_only_namecode = calib_only_namecode[strip_ind(calib_only_namecode[, "name"]) %in% Rmodobj$params$calib_only, , drop = FALSE]
  }
  allnames  = unique(c(allnames, Rmodobj$params$calib_only, calib_only_namecode[["code"]], calib_only_namecode[["calib_name"]]))

  # all definition names
  def_names = Rmodobj$func$names
  allnames  = c(allnames, paste0(def_names, c(rep("", length(def_names)), rep("_", length(def_names)))))

  # all index names
  allnames  = c(allnames, Rmodobj$model$dim[, "name"])

  return(sortN(allnames))
}

# generate aux data.frame from raw string model object
getauxtable = function(stringvec) {

  pos        = grep(":=", stringvec, fixed = TRUE)
  temp_aux   = stringvec[pos]
  if (length(temp_aux) == 0) return(NULL)

  temp_split = strsplit(temp_aux, ":=", fixed = TRUE)

  nn = length(temp_split)

  name  = rep(NA, nn)
  def   = rep(NA, nn)

  for (ii in 1:nn) {
    name[ii]  = temp_split[[ii]][1]
    def[ii]   = temp_split[[ii]][2]
  }

  return(data.frame("name" = trimws(name), "def" = trimws(def), "pos" = pos))
}

# checks aux table: no loop controls in intermediate terms, no duplicate definitions
auxtablechk = function(auxtable, orig_info, block) {

  if (is.null(auxtable)) return(auxtable)

  numerr = 0

  for (ii in seq_len(nrow(auxtable))) {
    str_code = auxtable[ii, "name"] %+% " := " %+% auxtable[ii, "def"]
    if (grepl("|", str_code, fixed = TRUE)) {
      Rmoderr(str_code, "loop controls are not allowed in intermediate terms", orig_info = orig_info, errortype = "grammar",
              hint = "Intermediate terms are inserted before loop controls are applied. Remove the loop control.")
      numerr = numerr + 1
    }
  }

  tmp_names = nospaces(auxtable[, "name"])
  for (ii in which(duplicated(tmp_names))) {
    str_code = auxtable[ii, "name"] %+% " := " %+% auxtable[ii, "def"]
    Rmoderr(str_code, "intermediate term '" %+% auxtable[ii, "name"] %+% "' is defined more than once", orig_info = orig_info, errortype = "grammar")
    numerr = numerr + 1
  }

  if (numerr > 0) {
    stoperr("grammar", "{numerr} grammar error{?s} found in '{block}' block.")
  }

  return(auxtable)
}

# get func-function parameter names
getfuncparams = function(stringvec) {

  out = data.frame("name" = character(0), "type" = character(0))

  if (length(stringvec) == 0) return(out)

  for (ii in seq_along(stringvec)) {
    rhs = getrhs(stringvec[ii])
    if (strdet(rhs, "\\bpartial\\b")) next

    tmp_args = c(getfuncargs(rhs, "function"))

    rhs = strrepl(rhs, "^function\\s*\\([A-Za-z0-9_,\\s]*\\)\\s*", "")
    if (rhs == "") next
    tmp_names = getnames(rhs)
    tmp_rm = (tmp_names[, "name"] %in% tmp_args) & (tmp_names[, "type"] == "symbol")

    out = rbind(out, tmp_names[!tmp_rm,])
  }

  return(out |> unique())
}

# get dimension from index string
getdimfromind = function(string) if (string == "") return(0) else return(strcount(string, ",") + 1)

# returns a data frame of all unrolled variables/parameters (name, code), sorted in time
# if one wants to create a dynindex pass predet names otherwise pass NULL
getnamecode = function(stringvec, modelstring, dynindex_create = FALSE, dynindex_predets = NULL, create_ss_calib = TRUE) {
  temp_list  = list()
  glob_time  = NULL
  nn         = length(stringvec)
  temp_names = NULL

  if (nn == 0) return(NULL)

  for (ii in 1:nn) {

    temp_varind = unique(unlist(strextr(paste0(modelstring, collapse = " "), "\\b" %+% stringvec[ii] %+% "\\[[a-z0-9\\+\\-,\\s]*\\]")))
    is_time_dep = any(strdet(temp_varind, "\\btt\\b"))
    if ((length(temp_varind) > 0) && is_time_dep) {
      temp_time = unique(unlist(strextr(temp_varind, "(?<=tt)[\\+\\-\\s]*[0-9]*(?=\\])"))) |> nospaces() |> ind2num() |> sortN()
    } else if ((length(temp_varind) > 0) && !is_time_dep) {
      temp_names = c(temp_names, temp_varind)
      next
    } else {
      temp_names = c(temp_names, stringvec[ii])
      next
    }

    glob_time = union(glob_time, c(temp_time)) |> sortN()

    for (jj in seq_along(temp_time)) {
      temp_list[[as.character(temp_time[jj])]] = c(temp_list[[as.character(temp_time[jj])]], temp_varind[mathdet(temp_varind, "tt" %+% ind2char(temp_time[jj]) %+% "]")])
    }
  }

  if (!is.null(glob_time)) glob_time = min(glob_time):max(glob_time)

  for (mytime in glob_time) {
    temp_names = c(temp_names, temp_list[[as.character(mytime)]])
  }

  count = rep(1, nn); names(count) = stringvec
  temp_codes = rep(NA, length(temp_names))
  temp_calib = rep(NA, length(temp_names))
  temp_ss    = rep(NA, length(temp_names))

  for (jj in seq_along(temp_names)) {
    if (mathdet(temp_names[jj], "[")) {
      temp_var = strip_ind(temp_names[jj])
      temp_codes[jj] = temp_var %+% "__" %+% count[temp_var]

      if (create_ss_calib) {
        if (strdet(temp_names[jj], "\\btt\\b")) {
          temp_ind   = split_name_ind(temp_names[jj])[2]
          temp_calib[jj] = temp_var %+% "0" %+% strrepl0(temp_ind, "(,?)\\s*tt\\s*(\\+|-)?\\s*[0-9]*\\]", "\\]")
          temp_ss[jj]    = strrepl0(temp_calib[jj], "0\\[", "\\[")
          temp_calib[jj] = mathrepl(temp_calib[jj], "[]", "")
          temp_ss[jj]    = mathrepl(temp_ss[jj], "[]", "")
        } else {
          temp_calib[jj] = temp_names[jj]
          temp_ss[jj]    = strrepl0(temp_calib[jj], "0\\[", "\\[")
        }
      }

      count[temp_var] = count[temp_var] + 1
    } else {
      temp_codes[jj] = temp_names[jj]
      if (create_ss_calib) temp_calib[jj] = temp_names[jj]
      if (create_ss_calib) temp_ss[jj]    = temp_names[jj]
    }
  }

  if (dynindex_create) {

    if (length(dynindex_predets) == 0) {
      is.predet = rep(FALSE, length(temp_names))
    } else {
      is.predet = strdet(temp_names, "\\b(" %+% paste0(dynindex_predets, collapse = "|") %+% ")\\b")
    }
    unrolledvar = unrollvars(stringvec, modelstring)[, "ss_name"]
    kk = length(unrolledvar)
    glob_time_char = paste0("tt", ind2char(glob_time))
    mm = length(glob_time)
    dynvars  = NULL

    for (ii in 1:mm) {
      temp_unrolledvar = strrepl(unrolledvar, "\\]", ", " %+% glob_time_char[ii] %+% "]")
      no_ind = !mathdet(unrolledvar, "]")
      temp_unrolledvar[no_ind] = paste0(temp_unrolledvar[no_ind], "[", glob_time_char[ii], "]")
      dynvars = c(dynvars, temp_unrolledvar)
    }

    controls = temp_names[!is.predet]
    controls = controls[!strdet(controls, "\\btt\\s*\\-\\s*[0-9]*\\b")] # kick out all lags tt-1, ...

    if (length(controls) == 0) {
      pos1 = kk * which(glob_time == 0) + 1L # take first >tt predet
    } else {
      pos1 = which(dynvars == controls[1]) # get position of first control
    }

    if (length(pos1) != 0) {
      dynpos = data.frame("name" = dynvars, "dynindex" = 1:(kk * mm) - pos1 + 1L)
      dynindex = dynpos[match(temp_names, dynpos[, "name"]), "dynindex"]
    } else
      dynindex = NA
  } else {
    dynindex  = rep(NA, length(temp_names))
    is.predet = rep(NA, length(temp_names))
  }

  out = data.frame("name"       = temp_names,
                   "namecpp"    = R2Cpp_expr(temp_names),
                   "code"       = temp_codes,
                   "calib_name" = temp_calib,
                   "ss_name"    = temp_ss,
                   "dynindex"   = dynindex,
                   "is.predet"  = is.predet)

  return(out)
}

# get unique words NOTE: index names can only be [a-z]*
getuwords = function(string, include_index = FALSE) {
  temp    = unlist(strextr(string, "[A-Za-z][A-Za-z0-9_]*(\\[.*?\\])*"))
  if (include_index) return(temp |> unique()) else return(strip_ind(temp) |> unique())
}

# converts vector of numeric indices to character and adds sign (0 = "")
ind2char = function(invec) {
  outvec = as.character(invec)
  invec  = sign(invec)
  outvec[invec == -1] = mathrepl(outvec[invec == -1], "-", " - ")
  outvec[invec == 0]  = ""
  outvec[invec == 1]  = " + " %+% outvec[invec == 1]
  return(outvec)
}

# converts vector of character indices to numeric values
ind2num = function(invec) {
  for (ii in seq_along(invec)) if (invec[ii] == "") invec[ii] = "0"
  return(as.numeric(invec))
}

# initialize dim (set tt = 1:300 if missing)
init_dim = function(stringvec, default = 300, verbose) {

  tt_default = "tt = 1:" %+% default

  if (all(strdet(stringvec, "\\btt\\b") == FALSE)) {
    stringvec = c(stringvec, tt_default)
    if (verbose) cli::cli_alert_info("Info: {fmtlin('tend')} defaults to {default}.")
  }
  stringvec = stringvec[stringvec != ""]

  return(stringvec)
}

insert_default_dims = function(loopctrl, indices, dim) {

  dim_names = setdiff(dim$name, "tt")

  for (i in seq_along(loopctrl)) {
    default_ind = character(0)
    if (length(indices[[i]]) == 0) next
    for (j in indices[[i]]) {
      default_ind = if (any(is.na(loopctrl[[i]]))) j else setdiff(j, loopctrl[[i]]$name)
      if ((length(default_ind) == 0) || (!(default_ind) %in% dim_names)) next
        default_ind_val = as.integer(dim$value[dim$name == default_ind])
        tmp_append = data.frame(name = default_ind, items = I(list(as.character(seq_len(default_ind_val)))))
        loopctrl[[i]] = if (any(is.na(loopctrl[[i]]))) tmp_append else rbind(loopctrl[[i]], tmp_append)
    }
  }
  return(loopctrl)
}

# converts vector of loop controls to list
loopctrl2list = function(stringlist, orig_info, block) {

  if (is.null(stringlist)) return(NULL)

  numerr = 0

  out = list()

  for (ii in seq_along(stringlist)) {

    hint = NULL

    stringlist[[ii]] = stringlist[[ii]][!is.na(stringlist[[ii]])]
    stringlist[[ii]] = stringlist[[ii]][!stringlist[[ii]] == ""]

    if (length(stringlist[[ii]]) < 1) {
      out[[ii]] = NA
    } else {
      raw_temp = trimws(stringlist[[ii]])
      temp = nospaces(stringlist[[ii]])
      temp_out = data.frame("name" = integer(), "items" = I(list()))
      for (jj in seq_along(temp)) {
        temp_split  = strsplit(temp[jj], "(?<!\\\\)=", perl = TRUE) |> unlist()
        if (length(temp_split) != 2) {
          numerr = numerr + 1
          hint = "A preproc statement requires exactly one '='. Use escaped '\\=' if replacement should contain '='."
          Rmoderr(raw_temp[jj], "unsuccessful parsing of loop arguments", orig_info = orig_info, errortype = "preproc", hint = hint)
        }

        temp_name   = temp_split[1]
        temp_items  = temp_split[2] |> strsplit("(?<!\\\\),", perl = T) |> unlist()

        expand = which(grepl("^[0-9]+:[0-9]+$", temp_items)) |> rev()

        for (i in expand) {
          temp_expand = as.character(eval(parse(text = temp_items[i])))
          temp_items  = append(temp_items[-i], temp_expand, after = i - 1)
        }

        # insert escaped characters
        temp_items = gsub("\\\\s", " ", temp_items)
        temp_items = gsub("\\\\,", ",", temp_items)
        temp_items = gsub("\\\\=", "=", temp_items)
        temp_items = gsub("\\\\:", ":", temp_items)

        if ((block == "preproc") && !strdet(temp_name, "^@[a-z]+$")) {
          numerr = numerr + 1
          hint = "The name of the replacement variable in the loop must be: REGEX: \"@[a-z]+\""
          Rmoderr(raw_temp[jj], "Invalid loop argument name", orig_info = orig_info, errortype = "preproc", hint = hint)
        }
        if ((block != "preproc") && !strdet(temp_name, "^[a-z]+$")) {
          numerr = numerr + 1
          hint = "The name of the replacement variable in the loop must be: REGEX: \"[a-z]+\""
          Rmoderr(raw_temp[jj], "Invalid loop argument name", orig_info = orig_info, errortype = "preproc", hint = hint)
        }
      temp_out[jj,] = list(temp_name, list(temp_items))
      }
      out[[ii]] = temp_out
    }
  }
  if (numerr > 0) {
    stoperr("preproc", "{numerr} error{?s} found in '{block}' block.")
  }

  return(out)
}

# searches and replaces within a vector of strings for a given data.frame(pattern, repl)
preprocrepl = function(stringvec, preprocreplobj) {

  if (is.null(stringvec)) return(NULL)
  if (nrow(preprocreplobj) == 0) return(stringvec)

  for (jj in seq_len(nrow(preprocreplobj))) {

    namepattern = preprocreplobj[jj, "pattern"] |> escape_regex() |> strrepl("\\s+", "\\\\s*")
    namepattern = "(?<!\\w)" %+% namepattern

    stringvec = strrepl(stringvec, namepattern, preprocreplobj[jj, "repl"])
  }
  return(stringvec)
}

# read Rmod file
readRmod = function(filename, verbose) {

  filelist = list()

  filelist$location    = cleanfilename(filename)

  .err  = NULL
  .warn = NULL

  # read Rmod file
  filelist$path        = dirname(filelist[["location"]])
  filelist$modname     = basename(filelist[["location"]]) |> strrepl("\\.Rmod$", "")
  filelist$str_raw     = tryCatch(withCallingHandlers(
                                    readLines(filelist[["location"]]),
                                              warning = function(w) {
                                                .warn <<- w
                                                invokeRestart("muffleWarning")
                                              }),
                                  error = function(e) {.err <<- e})

  # readLines throws error if file not found, but useful message has to be extracted from warning
  if (!is.null(.err) && !is.null(.warn)) stoperr("input", .warn[[1]])

  filelist$str         = cleanRmod0(filelist[["str_raw"]]) # remove only comments and tabs (row and col numbers still match)

  return(filelist)
}

# change names to codes in string vector and vice-versa
rennamecode = function(stringvec, namecode, name2code = TRUE, cpp = FALSE) {

  from = if (!cpp) "name" else "namecpp"
  to   = "code"

  if (!name2code) {
    from = "code"
    to   = if (!cpp) "name" else "namecpp"
  }

  rng = which(namecode[, from] != namecode[, to])

  for (i in rng) {

    namepattern = namecode[i, from]
    namepattern = mathrepl(namepattern, "[", "\\[")
    namepattern = mathrepl(namepattern, "]", "\\]")
    namepattern = mathrepl(namepattern, "+", "\\+")
    namepattern = mathrepl(namepattern, "-", "\\-")
    namepattern = "\\b" %+% namepattern %+% "(?![0-9])"

    stringvec = strrepl(stringvec, namepattern, namecode[i, to])
  }

  return(stringvec)
}

# remove allowed function names from string vector
rmallowednames = function(stringvec) {
  return(setdiff(stringvec, c(allowed_funcs(), "if", "else")))
}

# extracts Rmod sections for known keyword headings
blockRmod = function(instring) {

  valid_keywords = Rmod_block_keywords() %+% ":"
  valid_breaks   = "end" #c("end;", "end", "end:")
  raw_keywords   = Rmod_block_keywords_raw()

  out = NULL
  current_section = NULL

  for (current_line in instring) {

    if (is.null(current_section) || !(current_section %in% raw_keywords)) {
      current_line = current_line |> nocomments()
    }

    current_line_trimmed = trimws(current_line)

    if (current_line_trimmed %in% c(valid_keywords)) {
      current_section = strrepl(current_line_trimmed, ":$", "")
      next
    }
    if (current_line_trimmed %in% c(valid_breaks)) {
      current_section = NULL
      next
    }

    if (!is.null(current_section)) {
      out[[current_section]] = c(out[[current_section]], current_line)
    }
  }

  return(out)
}

# split calib section into parameter declarations and calibration equations
split_calib_decl = function(stringvec) {

  rearrange_implicit = TRUE # internal option

  nn = length(stringvec)

  params       = character(0)
  emptymat     = matrix(c(character(0), character(0)), ncol = 2)

  constvaluedecl    = emptymat
  valuedecl         = emptymat
  promiseddecl      = emptymat
  explicitdecl      = emptymat
  shimplicitdecl    = emptymat
  implicitdecl      = emptymat
  implicitvaldecl   = emptymat
  functiondecl      = emptymat

  ii = 0

  for (string in stringvec) {

    ii = ii + 1

    isconst = FALSE

    if (strdet(string, "^[A-Za-z][A-Za-z0-9_]*\\s*\\|\\s*const")) {
      isconst = TRUE
      string = strrepl(string, "^([A-Za-z][A-Za-z0-9_]*)\\s*\\|\\s*const", "\\1")
    }

    if (!isconst && strdet(string, "^[A-Za-z][A-Za-z0-9_].*\\|\\s*const")) {
      stoperr("syntax", "Invalid use of 'const' in 'calib' block: {string}")
    }

    stringdecl = strsplit(string, ":", fixed = TRUE)[[1]]
    if (length(stringdecl) == 1) stringdecl = c("", stringdecl)

    if (!isexpr(stringdecl[2])) stoperr("syntax", "Invalid syntax in 'calib' block: {stringdecl[2]}")
    if (!listcheck(expr2ast(parse(text = stringdecl[2])))) stoperr("syntax", "Invalid syntax in 'calib' block: {stringdecl[2]}")

    lhs = getlhs(stringdecl[2])
    rhs = getrhs(stringdecl[2])
    if (lhs == "") lhs = stringdecl[2]

    lhs_is_name     = (length({temp = getnames(lhs, include_index = TRUE)[, "name"]}) == 1) && (temp == lhs)
    stringdecl[1]   = strip_calibzero(if (stringdecl[1] == "") "" else strip_ind(stringdecl[1]))
    same_name       = (length({temp = getnames(lhs, include_index = FALSE)[, "name"]}) == 1) && (temp == stringdecl[1])

    if (lhs_is_name && (stringdecl[1] == "")) {
      stringdecl[1] = strip_calibzero(strip_ind(lhs))
      same_name     = TRUE
    }

    rhs_is_empty = (rhs == "") # means no "="
    rhs_is_value = is_val(rhs) # is_val("") -> FALSE

    if ((stringdecl[1] == "") && (lhs_is_name)) stringdecl[1] = getnames(lhs, include_index = FALSE)[, "name"]

    # value declaration
    if (lhs_is_name && rhs_is_value && same_name) {
      if (isconst) {
        constvaluedecl = rbind(constvaluedecl, stringdecl)
      } else {
        valuedecl = rbind(valuedecl, stringdecl)
      }
      params = c(params, stringdecl[1])
    }

    # promised declaration
    if (lhs_is_name && rhs_is_empty && same_name) {
      if (stringdecl[1] != strip_calibzero(getnames(lhs, include_index = FALSE)[, "name"])) stoperr("logic", "Inconsistent promised declaration: {string}")
      promiseddecl = rbind(promiseddecl, stringdecl)
      params = c(params, stringdecl[1])
    }

    # explicit declaration
    if (lhs_is_name && same_name && !rhs_is_empty && !rhs_is_value) {
      if (stringdecl[1] != strip_calibzero(getnames(lhs, include_index = FALSE)[, "name"])) stoperr("logic", "Inconsistent explicit declaration: {string}")
      explicitdecl = rbind(explicitdecl, stringdecl)
      params = c(params, stringdecl[1])
    }

    # short-hand implicit declaration
    if (lhs_is_name && rhs_is_empty && !same_name) {
      shimplicitdecl = rbind(shimplicitdecl, stringdecl)
      params = c(params, stringdecl[1])
    }

    # implicit value declaration
    if (lhs_is_name && rhs_is_value && !same_name) {
      implicitvaldecl = rbind(implicitvaldecl, stringdecl)
      params = c(params, stringdecl[1])
    }

    # implicit declaration
    if ((!lhs_is_name && !rhs_is_empty) || (!same_name && !rhs_is_empty && !rhs_is_value)) {
      # TODO: if an expression is truly explicit can only be known if using the full user-functions (with all parameters as arguments)
      if (rearrange_implicit) explicit_try = stringdecl[2] |> eq_bring2lhs() |> explicit_solve(stringdecl[1])
      if (!rearrange_implicit || explicit_try == FALSE) {
        implicitdecl = rbind(implicitdecl, stringdecl)
      } else {
        explicitdecl = rbind(explicitdecl, c(stringdecl[1], paste(stringdecl[1], "=", explicit_try)))
      }
      params = c(params, stringdecl[1])
    }

    if (!lhs_is_name && rhs_is_empty) stoperr("syntax", "Invalid declaration: {string}")
  }

  # fill short-hand implicit value declarations
  if (length(shimplicitdecl) > 0) {
    for (i in seq_len(nrow(shimplicitdecl))) {
      tmp_valuedecl_name    = valuedecl[, 1] %+% "0"
      tmp_explicitdecl_name = explicitdecl[, 1] %+% "0"
      tmp_posv = which(tmp_valuedecl_name == shimplicitdecl[, 2])
      tmp_pose = which(tmp_explicitdecl_name == shimplicitdecl[, 2])
      if (length(tmp_posv) > 0) {
        implicitdecl = rbind(implicitdecl, c(shimplicitdecl[, 1], valuedecl[max(tmp_posv), 2]))
        valuedecl = valuedecl[-tmp_posv, ]
      } else if (length(tmp_pose) > 0) {
        implicitdecl = rbind(implicitdecl, c(shimplicitdecl[, 1], explicitdecl[max(tmp_pose), 2]))
        explicitdecl = explicitdecl[-tmp_pose, ]
      } else {
        stoperr("logic", "No corresponding value declaration found: {paste0(shimplicitdecl[i,], collapse = ':')}")
      }
    }
  }

  if (length(params) != nn) stoperr("syntax", "Invalid declaration in 'calib' block: not all lines could be parsed!")

  params = unique(params)

  # TODO: insert valuedecl into explicitdecl and check again if now valuedecl
  rownames(constvaluedecl) = NULL; rownames(valuedecl) = NULL; rownames(promiseddecl) = NULL; rownames(explicitdecl) = NULL; rownames(implicitvaldecl) = NULL; rownames(implicitdecl) = NULL; rownames(functiondecl) = NULL

  constdf = data.frame("name" = character(0), "value" = numeric(0))

  for (i in seq_along(constvaluedecl[, 2])) constdf = rbind(constdf, data.frame("name" = constvaluedecl[i, 1], "value" = eval(parse(text = getrhs(constvaluedecl[i, 2])))))

  return(list("params"          = params,
              "valuedecl"       = valuedecl,
              "promiseddecl"    = promiseddecl,
              "explicitdecl"    = explicitdecl,
              "implicitvaldecl" = implicitvaldecl,
              "implicitdecl"    = implicitdecl,
              "functiondecl"    = functiondecl,
              "constvaluedecl"  = constvaluedecl,
              "constdf"         = constdf)
        )

}

# split model equations in actual equation and |loopctrl statements|
split_loopctrl = function(stringvec, block = "model") {

  if (is.null(stringvec)) return(NULL)

  if (block == "calib") stringvec = stringvec |> strrepl("\\s*\\|\\s*const\\b", "$const")

  out = strsplit(stringvec, "\\|")
  out_lhs = lapply(out, function(x) x[1] |> trimws()) |> unlist()
  out_rhs = lapply(out, function(x) x[-1] |> trimws())

  if (block == "calib") out_lhs = out_lhs |> strrepl("\\$const\\b", " | const")

  return(list("lhs" = out_lhs, "rhs" = out_rhs))
}

# split options sections into list, removes invalid options, checks syntax
split_opts = function(stringvec, default) {

  if (length(stringvec) == 0) return(NULL)

  valid_opts = names(default)

  temp_opt = nospaces(unlist(strsplit(stringvec, ";")))
  opts = getlhs(temp_opt, "=")
  vals = getrhs(temp_opt, "=")

  valid = match(valid_opts, opts)
  invalid = setdiff(opts, valid_opts) |> setdiff("")

  fopts = list()

  for (i in valid) {
    if (is.na(i)) next
    fopts[[opts[i]]] = parse(text = vals[[i]])[[1]]
  }

  return(list(fopts = fopts, invalid = invalid))
}

# split model section into variable declaration and rest
split_model_decl = function(stringvec, orig_info) {

  # split w.r.t. ':'
  temp = do.call(rbind, lapply(strsplit0(stringvec, ":", perl = TRUE), function(x) if (length(x) == 2) x else NA))
  lhs  = temp[, 1]

  invalid = which(is.na(lhs))

  if (length(invalid) > 0) {
    for (i in invalid) {
      Rmoderr(stringvec[i],
              "no valid declaration in model block",
              orig_info = orig_info,
              show = "line",
              errortype = "grammar")
    }
    stop0("grammar")
  }

  rhs  = temp[, 2]
  lhs  = lapply(strsplit(lhs, "|", fixed = TRUE), nospaces)

  varsdecl = do.call(rbind, lapply(lhs, function(x) {

    is.predet = FALSE
    bounds    = NA
    slack.eq  = NA

    var_name = x[1]

    if (length(x) > 1) {
      decl_rest  = x[2:length(x)]
      decl_found = 0

      tmp_found  = strdet(decl_rest, "^predet$")
      if (any(tmp_found)) {
        decl_found = decl_found + 1
        is.predet  = TRUE
      }

      tmp_found  = strdet(decl_rest, "^bounds\\b")
      if (any(tmp_found)) {
        decl_found = decl_found + 1
        bounds   = decl_rest[max(which(tmp_found))]
      }

      tmp_found  = strdet(decl_rest, "^slack\\s*=")
      if (any(tmp_found)) {
        decl_found = decl_found + 1
        slack.eq   = decl_rest[max(which(tmp_found))]
      }

      if (decl_found != length(decl_rest)) {cli::cli_alert_danger("Invalid declaration in 'model' block: {paste(x, collapse = \"|\")}"); stop0("grammar")}
    }
    data.frame("name" = var_name, "is.predet" = is.predet, "bounds" = bounds, "slack.eq" = slack.eq)

  }))

  predetsdecl       = varsdecl[varsdecl[, 2] == TRUE, ] |> sortdf()
  nonpredetsdecl    = varsdecl[varsdecl[, 2] == FALSE, ] |> sortdf()

  vars_unsorted    = varsdecl[, 1]

  varsdecl         = rbind(predetsdecl, nonpredetsdecl)
  wherebounds      = which(!is.na(varsdecl[, 3]))
  boundsdecl       = varsdecl[wherebounds, c(1, 3, 4)]

  vars   = varsdecl[, 1]

  if (nrow(boundsdecl) == 0) {
    bounds = data.frame("var" = character(0), "slack.eq" = character(0), "min" = double(0), "max" = double(0))
  } else {
    bounds = data.frame("var" = boundsdecl[, "name"], "slack.eq" = boundsdecl[, "name"], "min" = rep(NA, nrow(boundsdecl)), "max" = rep(NA, nrow(boundsdecl)))
    for (kk in seq_len(nrow(boundsdecl))) {
      bounds[kk, "min"] = suppressWarnings(as.numeric(strextr(boundsdecl[kk, 2], "(?<=\\[).+(?=,)")[[1]]))
      bounds[kk, "max"] = suppressWarnings(as.numeric(strextr(boundsdecl[kk, 2], "(?<=,).+(?=\\])")[[1]]))
      temp_slack_var = strextr(nospaces(boundsdecl[kk, 3]), "(?<=slack=).+$")[[1]]
      temp_slack = varsdecl[varsdecl[, "name"] == temp_slack_var, 1]

      if ((length(temp_slack_var) > 0) && (length(temp_slack) == 0)) {
        Rmoderr(paste0("slack = ", temp_slack_var), "Unknown slack equation!", orig_info = orig_info, errortype = "grammar")
        stop0("grammar")
      }

      if (length(temp_slack) > 0) bounds[kk, "slack.eq"] = temp_slack
    }
  }

  if (any(is.na(bounds[, c("slack.eq", "min", "max")]))) {cli::cli_alert_danger("Bounds information is invalid because it is not numeric!"); stop0("grammar")}

  if (length(predetsdecl) == 0) predets = NULL else predets = predetsdecl[, 1]

  bounds$is.predet = bounds[, 1] %in% predets

  return(list("vars" = trimws(vars) |> unique(),
              "vars_unsorted" = trimws(vars_unsorted) |> unique(),
              "predets" = trimws(predets) |> unique(),
              "bounds" = bounds,
              "rhs" = rhs))
}

# split a string (or vector of strings) into name and index
split_name_ind = function(string) {

  out = data.frame("name" = character(0), "index" = character(0))
  if (length(string) == 0) return(out)

  temp = strsplit(strrepl0(string, "\\[", "\n["), "\\n")

  for (i in seq_along(temp)) {
    out = rbind(out,
                list("name"  = temp[[i]][1],
                     "index" = if (length(temp[[i]]) > 1) temp[[i]][2] else ""))
  }
  return(out)
}

# strip a vector of names from their indices
strip_ind = function(string) return(split_name_ind(string)[, "name"])

# strip a string containing a variable name from the trailing calib-0
#   if not found return input string
strip_calibzero = function(string) {
  if ((!strdet(string, "^[A-Za-z][A-Za-z0-9_]*(?=0$)")) || (length(string) == 0)) {
    return(string)
  } else {
    return(substr(string, 1, nchar(string) - 1))
  }
}

# inserts 0 for tt
tt_replace = function(stringvec) {
  strrepl(stringvec, "\\btt\\b", "0")
}

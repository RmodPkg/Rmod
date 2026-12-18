# generates symbolic resid and jacobian function of model system
genresjacfunc = function(Rmodobj, type = "", usetempterms = TRUE, use.ad = FALSE, cpp = FALSE,
                         cache_Deriv = NULL, hashfuncstr, envir, drule = Deriv::drule, int_specs = NULL) {

  if (type != "ss") type = "dyn"

  if (type == "ss") {
    myceq  = Rmodobj$model$ss_str # characteristic equations
    mycode = Rmodobj$vars$ss_namecode
    myparamscode = Rmodobj$params$ss_namecode
  } else {
    type   = "dyn"
    myceq  = Rmodobj$model$str # characteristic equations
    mycode = Rmodobj$vars$namecode
    myparamscode = Rmodobj$params$namecode
  }

  fname    = type %+% "_func"
  args     = ".ins, .compJac = TRUE, tt"
  vars     = mycode[, "name"]
  myvars   = mycode[, "code"]
  params   = myparamscode[, "name"]
  params_calib     = myparamscode[, "calib_name"]
  params_tend      = params |> strrepl("\\btt\\s*(\\-|\\+)*\\s*[0-9]*", "tend")
  params_tend_cpp  = params |> strrepl("\\btt\\s*(\\-|\\+)*\\s*[0-9]*", "tend - 1")

  int_info          = Rmodobj[["integrate"]]
  if (!is.null(int_info) && length(int_info[["targets"]]) > 0) {
    func_addparamargs = int_addparamargs_for_specs(int_specs, int_info[["addparamargs"]])
    func_names        = names(func_addparamargs)
  } else {
    func_names        = Rmodobj$func$names
    func_addparamargs = Rmodobj$func$addparamargs
  }

  annotate = Rmodobj$option$annotate
  assignsymb = rep("<<-", length(vars))

  ttind   = rep(NA, length(vars))
  ttindp  = rep(NA, length(params))

  # deal with lags
  lagind = strdet(vars, "\\btt\\s*\\-\\s*[0-9]+")
  lagn   = sum(lagind)
  ttind[lagind] = strextr(vars[lagind], "\\btt\\s*\\-\\s*[0-9]+") |> unlist()

  lagindp = strdet(params, "\\btt\\s*\\-\\s*[0-9]+")
  lagnp   = sum(lagindp)
  ttindp[lagindp] = strextr(params[lagindp], "\\btt\\s*\\-\\s*[0-9]+") |> unlist()

  # deal with leads (other than tt + 1)
  leadind = strdet(vars, "\\btt\\s*\\+\\s*(?!1\\b)[0-9]+") # exclude just "1"
  leadn   = sum(leadind)
  ttind[leadind] = strextr(vars[leadind], "\\btt\\s*\\+\\s*(?!1\\b)[0-9]+") |> unlist()

  leadindp = strdet(params, "\\btt\\s*\\+\\s*(?!1\\b)[0-9]+") # exclude just "1"
  leadnp   = sum(leadindp)
  ttindp[leadindp] = strextr(params[leadindp], "\\btt\\s*\\+\\s*(?!1\\b)[0-9]+") |> unlist()

  varscopy        = vars
  paramscopy      = params

  if ((lagn > 0) || (leadn > 0) || (lagnp > 0) || (leadnp > 0)) {
    lagleadtext = "\n"
    if (cpp) lagleadtext_cpp = "\n"
  } else {
    lagleadtext     = ""
    lagleadtext_cpp = ""
  }

  if ((lagn > 0) || (leadn > 0)) {
    vars[lagind | leadind] = mathrepl(vars[lagind | leadind], "[", "_")
    vars[lagind | leadind] = mathrepl(vars[lagind | leadind], "]", "")
    vars[lagind | leadind] = mathrepl(vars[lagind | leadind], ",", "_")
    vars[lagind]  = mathrepl(vars[lagind], "-", "_lag_") |> nospaces()
    vars[leadind] = mathrepl(vars[leadind], "+", "_lead_") |> nospaces()

    assignsymb[lagind | leadind] = "=  "

    for (i in which(lagind)) {
      lagleadtext = paste0(lagleadtext, "\tif (" %+% ttind[i] %+% " > 0) " %+% varscopy[i] %+% " <<- " %+% vars[i] %+% "\n")
      if (cpp) lagleadtext_cpp = paste0(lagleadtext_cpp, "\tif (" %+% ttind[i] %+% " >= 0) " %+% nospaces(R2Cpp_expr(varscopy[i])) %+% " = " %+% vars[i] %+% ";\n") # tt - 1
    }
    for (i in which(leadind)) {
      lagleadtext = paste0(lagleadtext, "\tif (" %+% ttind[i] %+% " <= tend) " %+% varscopy[i] %+% " <<- " %+% vars[i] %+% "\n")
      if (cpp) lagleadtext_cpp = paste0(lagleadtext_cpp, "\tif (" %+% ttind[i] %+% " < tend) " %+% nospaces(R2Cpp_expr(varscopy[i])) %+% " = " %+% vars[i] %+% ";\n") # tt - 1
    }
  }

  if ((lagnp > 0) || (leadnp > 0)) {
    params[lagindp | leadindp] = mathrepl(params[lagindp | leadindp], "[", "_")
    params[lagindp | leadindp] = mathrepl(params[lagindp | leadindp], "]", "")
    params[lagindp | leadindp] = mathrepl(params[lagindp | leadindp], ",", "_")
    params[lagindp]  = mathrepl(params[lagindp], "-", "_lag_") |> nospaces()
    params[leadindp] = mathrepl(params[leadindp], "+", "_lead_") |> nospaces()

    for (i in which(lagindp)) {
      lagleadtext = paste0(lagleadtext, "\t" %+% blanks(params[i], 25) %+% " = if (" %+% ttindp[i] %+% " < 1) " %+% params_calib[i] %+% " else " %+% paramscopy[i] %+% "\n")
      if (cpp) lagleadtext_cpp = paste0(lagleadtext_cpp, "\tconst double " %+% blanks(params[i], 25) %+% " = (" %+% ttindp[i] %+% " < 0) ? " %+% R2Cpp_expr(params_calib[i]) %+% " : " %+% R2Cpp_expr(paramscopy[i]) %+% ";\n") # tt - 1
    }
    for (i in which(leadindp)) {
      lagleadtext = paste0(lagleadtext, "\t" %+% blanks(params[i], 25) %+% " = if (" %+% ttindp[i] %+% " > tend) " %+% params_tend[i] %+% " else " %+% paramscopy[i] %+% "\n")
      if (cpp) lagleadtext_cpp = paste0(lagleadtext_cpp, "\tconst double " %+% blanks(params[i], 25) %+% " = (" %+% ttindp[i] %+% " > tend - 1) ? " %+% R2Cpp_expr(params_tend_cpp[i]) %+% " : " %+% R2Cpp_expr(paramscopy[i]) %+% ";\n") # tt - 1
    }
  }

  ftext = fname %+% " = function(" %+% args %+% ") {\n"
  text = NULL
  for (i in seq_along(vars)) text = c(text, "\t" %+% blanks(vars[i], 25) %+% " " %+% assignsymb[i] %+% " .ins[" %+% i %+% "]")
  text = c(text, lagleadtext)

  if (cpp) {
    text_cpp = c(Cpp_resources[[fname]], "")
    for (i in seq_along(vars)) text_cpp = c(text_cpp, "\t" %+% blanks((if (i %in% which(lagind | leadind)) "const double " else NULL) %+% R2Cpp_expr(vars[i]), 30) %+% " = _ins(" %+% as.character(i - 1) %+% ");")
    text_cpp = c(text_cpp, lagleadtext_cpp)
  }

  if (use.ad) {
    noderiv_chk(myceq |> rennamecode(mycode, TRUE) |> rennamecode(myparamscode, TRUE), myvars, Rmodobj[["func"]][["str"]], envir, drule = drule, int_specs = int_specs)
    gen_out  = genad(type, myceq, mycode, myvars, func_names, func_addparamargs, annotate, cpp)
    gen_text = c(gen_out[[1]], "\tif (.compJac) {\n")
    if (cpp) gen_text_cpp = attr(gen_out[[1]], "cpp")
  } else {
    gen_resid = genresid(type, myceq, mycode, myparamscode, func_names, func_addparamargs, annotate, cpp)
    gen_out   = genjacob(type, myceq, mycode, myvars, myparamscode, func_names, func_addparamargs,
                         usetempterms, annotate, cpp, cache_Deriv, hashfuncstr, envir, drule = drule)
    gen_text  = c(gen_resid, "\tif (.compJac) {\n", gen_out[[1]])
    if (cpp) {
      tmp_cpp = attr(gen_out[[1]], "cpp")
      gen_text_cpp = c(attr(gen_resid, "cpp"), tmp_cpp[1], "\tif (_compJac) {", tmp_cpp[2:length(tmp_cpp)], "\t}\n")
    }
  }

  gen_nz    = gen_out[[2]]
  ind_zero  = gen_out[[3]]

  ind = c(lagind | leadind, lagindp | leadindp)
  vars_params      = c(vars, params)
  vars_params_copy = c(varscopy, paramscopy)

  for (i in which(ind)) {
    tmp_pattern = vars_params_copy[i]
    tmp_pattern = mathrepl(tmp_pattern, "[", "\\[")
    tmp_pattern = mathrepl(tmp_pattern, "]", "\\]")
    tmp_pattern = strrepl(tmp_pattern, "\\s*\\+\\s*", "\\\\s*\\\\+\\\\s*")
    tmp_pattern = strrepl(tmp_pattern, "\\s*\\-\\s*", "\\\\s*\\-\\\\s*")
    tmp_pattern = paste0("\\b", tmp_pattern)

    gen_text = strrepl(gen_text, tmp_pattern, vars_params[i])

    if (cpp) {
      tmp_pattern = R2Cpp_expr(vars_params_copy[i])
      tmp_pattern = mathrepl(tmp_pattern, "(", "\\(")
      tmp_pattern = mathrepl(tmp_pattern, ")", "\\)")
      tmp_pattern = strrepl(tmp_pattern, "\\s*\\+\\s*", "\\\\s*\\\\+\\\\s*")
      tmp_pattern = strrepl(tmp_pattern, "\\s*\\-\\s*", "\\\\s*\\-\\\\s*")
      tmp_pattern = paste0("\\b", tmp_pattern)

      gen_text_cpp = strrepl(gen_text_cpp, tmp_pattern, vars_params[i]) # with or without spaces
    }
  }

  textend = "\t" %+% blanks("attr(.resid,\"jac\")", 25) %+% " = .jac\n\n\t}"

  if (use.ad) {
    text = c(ftext, gen_text, textend, "", text)
  } else {
    text = c(ftext, text, gen_text, textend)
  }

  text = c(text, "\n\treturn(.resid)\n}\n")

  if (cpp) {
    text_cpp = c(text_cpp, gen_text_cpp)
    text_cpp = c(text_cpp, "\treturn T_resjac(_resid,_jac);\n}\n")
    attr(text, "cpp") = text_cpp
  }

  return(list("text" = text, "nzpos" = gen_nz, "ind_zero" = ind_zero))
}

# generates jacobian of model system
genjacob = function(type, myceq, mycode, myvars, myparamscode, func_names, func_addparamargs,
                    usetempterms = TRUE, annotate = TRUE, cpp = FALSE, cache_Deriv = NULL, hashfuncstr, envir, drule = Deriv::drule) {

  jacob_str   = NULL
  terms_name  = NULL
  terms_value = NULL
  terms_str   = NULL
  nz          = 0 # non-zero derivative counter
  nzpos       = NULL
  mm          = 0 # temporary terms counter

  jacob_str_cpp = NULL
  terms_str_cpp = NULL

  cpp_vec           = Cpp_resources[["vec"]]
  cpp_mat           = Cpp_resources[["mat"]]
  cpp_vec_zeros     = Cpp_resources[["vec_zeros"]]
  cpp_mat_zeros     = Cpp_resources[["mat_zeros"]]

  sparse          = (type != "ss")

  # replace indexed variable names such that Deriv() works
  myceq  = rennamecode(myceq, mycode, TRUE)
  myceq  = rennamecode(myceq, myparamscode, TRUE)

  nz_per_var = rep(0, length(myvars))

  nz_pot = findnonzero(myceq, myvars)

  for (ii in seq_along(myceq)) {

    myceq_current = myceq[ii]

    for (jj in seq_along(myvars)) {

      if (nz_pot[ii, jj] == TRUE) {

        temp_derivstr      = Derivstr(myceq_current, as.character(myvars[jj]), cache.exp = usetempterms,
                                      cache_Deriv = cache_Deriv, hashfuncstr = hashfuncstr, env = envir, drule = drule)
        temp_derivat       = temp_derivstr[["derivat"]]
        temp_terms_name    = temp_derivstr[["terms"]][, 1]
        temp_terms_value   = temp_derivstr[["terms"]][, 2]

        nn = length(temp_terms_name)

        if (nn > 0) {

          for (kk in 1:nn) {
            new_value = temp_terms_value[kk]
            already_exists = which(terms_value == new_value)
            old_name = temp_terms_name[kk]

            if (length(already_exists) > 0) {
              new_name = terms_name[already_exists]
            } else {
              mm = mm + 1
              new_name = ".x" %+% as.character(mm)

              terms_name[mm]   = new_name
              terms_value[mm]  = new_value
            }

            temp_derivat     = strrepl(temp_derivat, "\\" %+% old_name %+% "\\b", new_name) # need to escape .
            temp_terms_value = strrepl(temp_terms_value, "\\" %+% old_name %+% "\\b", new_name) # need to escape .
          }
        }

        nz_per_var[jj] = nz_per_var[jj] + 1
        if (annotate) {
          tmp_annotate = "derivative of " %+% type %+% "_equation " %+% ii %+% " w.r.t. " %+% myvars[jj]
          jacob_str    = c(jacob_str, "\t# " %+% tmp_annotate)
          if (cpp) jacob_str_cpp = c(jacob_str_cpp, "\t// " %+% tmp_annotate)
        }
        if (sparse) {
          nz = nz + 1
          jacob_str = c(jacob_str, "\t" %+% blanks(".jac[" %+% nz %+% "]", 25) %+% " = " %+% temp_derivat)
          if (cpp) jacob_str_cpp = c(jacob_str_cpp, "\t" %+% blanks("_jac(" %+% as.character(nz - 1) %+% ")", 25) %+% " = " %+% R2Cpp_expr(temp_derivat) %+% ";")
        } else {
          jacob_str = c(jacob_str, paste0("\t", blanks(paste0(".jac[", ii, ", ", jj, "]"), 25), " = ", temp_derivat))
          if (cpp) jacob_str_cpp = c(jacob_str_cpp, paste0("\t", blanks(paste0("_jac(", ii - 1, ", ", jj - 1, ")"), 25), " = ", R2Cpp_expr(temp_derivat), ";"))
        }

      }
    }

  }

  if (!is.null(terms_name)) {
    terms_str = paste0("\t", blanks(terms_name, 25), " = ", terms_value)
    if (cpp) terms_str_cpp = paste0("\t", blanks("double " %+% mathrepl(terms_name, ".", "_"), 25), " = ", R2Cpp_expr(terms_value), ";")
  }

  if (sparse) {
    nzpos = which(nz_pot == TRUE, arr.ind = TRUE)
    nzpos = nzpos[order(nzpos[, 1]), ]
    jac_init = "\t" %+% blanks(".jac", 25) %+% " = rep(0.0, " %+% nz %+% ")\n"
    if (cpp) jac_init_cpp = "\t" %+% blanks(cpp_vec %+% " _jac", 25) %+% " = " %+% cpp_vec_zeros %+% brack(nz) %+% ";\n"
  } else {
    jac_init = "\t" %+% blanks(".jac", 25) %+% " = matrix(0.0, " %+% length(myceq) %+% ", " %+% length(myvars) %+% ")\n"
    if (cpp) jac_init_cpp = "\t" %+% blanks(cpp_mat %+% " _jac", 25) %+% " = " %+% cpp_mat_zeros %+% brack(length(myceq) %+% ", " %+% length(myvars)) %+% ";\n"
  }

  jacob_str = c(jac_init, "", if (!is.null(terms_str)) c(terms_str, ""), jacob_str, "")
  if (cpp) jacob_str_cpp = c(jac_init_cpp, "", if (!is.null(terms_str_cpp)) c(terms_str_cpp, ""), jacob_str_cpp, "")

  # undo indexed variable name replacement
  jacob_str = rennamecode(jacob_str, mycode, FALSE)
  jacob_str = rennamecode(jacob_str, myparamscode, FALSE)

  if (cpp) {
    jacob_str_cpp = rennamecode(jacob_str_cpp, mycode, FALSE, cpp = TRUE)
    jacob_str_cpp = rennamecode(jacob_str_cpp, myparamscode, FALSE, cpp = TRUE)
  }

  if (is.null(nzpos)) nzpos = integer(length = 0)

  ind_zero = which(nz_per_var == 0)

  if (cpp) {
    # add parameters as C++ function arguments
    for (ii in seq_along(func_names)) {
      jacob_str_cpp = strrepl(jacob_str_cpp, "\\b" %+% func_names[ii] %+% "\\(", func_names[ii] %+% "(" %+% mathrepl(func_addparamargs[ii], ",", ", "))
    }
    attr(jacob_str, "cpp") = jacob_str_cpp
  }

  return(list(jacob_str, nzpos, ind_zero))
}

# generates residuals of model system
genresid = function(type, myceq, mycode, myparamscode, func_names, func_addparamargs, annotate = TRUE, cpp = FALSE) {

  text = NULL
  text_cpp = NULL

  cpp_vec       = Cpp_resources[["vec"]]
  cpp_vec_zeros = Cpp_resources[["vec_zeros"]]

  myceq  = rennamecode(myceq, mycode, TRUE)
  myceq  = rennamecode(myceq, myparamscode, TRUE)

  myceq = niceeq(myceq)

  text = c(text, "\t" %+% blanks(".resid", 25) %+% " = rep(NA, " %+% length(myceq) %+% ")\n")
  if (cpp) text_cpp = c(text_cpp, "\t" %+% blanks(cpp_vec %+% " _resid", 25) %+% " = " %+% cpp_vec_zeros %+% brack(length(myceq)) %+% ";\n")

  for (ii in seq_along(myceq)) {
    if (annotate) {
      tmp_annotate = type %+% "_equation " %+% ii
      text = c(text, "\t# " %+% tmp_annotate)
      if (cpp) text_cpp = c(text_cpp, "\t// " %+% tmp_annotate)
    }
    text = c(text, "\t" %+% blanks(".resid[" %+% ii %+% "]", 25) %+% " = " %+% myceq[ii])
    if (cpp) text_cpp = c(text_cpp, "\t" %+% blanks("_resid(" %+% as.character(ii - 1) %+% ")", 25) %+% " = " %+% R2Cpp_expr(myceq[ii]) %+% ";")
  }

  text = c(text, "")
  if (cpp) {
    # add parameters as C++ function arguments
    for (ii in seq_along(func_names)) {
      text_cpp = strrepl(text_cpp, "\\b" %+% func_names[ii] %+% "\\(", func_names[ii] %+% "(" %+% func_addparamargs[ii])
    }
    text_cpp = c(text_cpp, "")
  }

  text = rennamecode(text, mycode, FALSE)
  text = rennamecode(text, myparamscode, FALSE)

  if (cpp) {
    text_cpp = rennamecode(text_cpp, mycode, FALSE, cpp = TRUE)
    text_cpp = rennamecode(text_cpp, myparamscode, FALSE, cpp = TRUE)
    attr(text, "cpp") = text_cpp
  }

  return(text)
}

# generates resid and jacobian (automatic differentiation) of model system
genad = function(type, myceq, mycode, myvars, func_names, func_addparamargs, annotate = TRUE, cpp = FALSE) {

  ad_str       = NULL
  ad_vars      = NULL
  ad_text      = NULL
  ad_init      = NULL
  ad_resid     = NULL
  ad_jacob     = NULL

  ad_str_cpp   = NULL
  ad_vars_cpp  = NULL
  ad_text_cpp  = NULL
  ad_init_cpp  = NULL
  ad_resid_cpp = NULL
  ad_jacob_cpp = NULL

  cpp_vec       = Cpp_resources[["vec"]]
  cpp_vec_zeros = Cpp_resources[["vec_zeros"]]
  cpp_mat       = Cpp_resources[["mat"]]
  cpp_mat_zeros = Cpp_resources[["mat_zeros"]]
  cpp_vec_ad    = Cpp_resources[["vec_ad"]]
  cpp_vec_unit  = Cpp_resources[["vec_unit"]]
  cpp_veci      = Cpp_resources[["veci"]]

  nzpos        = NULL

  sparse       = (type != "ss")

  # replace indexed variable names such that dual() works
  myceq  = rennamecode(myceq, mycode, TRUE)
  myceq  = niceeq(myceq)
  nz_pot = findnonzero(myceq, myvars)

  ad_init = c(ad_init, "\t" %+% blanks(".resid", 25) %+% " = rep(NA, " %+% length(myceq) %+% ")")
  if (cpp) ad_init_cpp = c(ad_init_cpp, "\t" %+% blanks(cpp_vec %+% " _resid", 25) %+% " = " %+% cpp_vec_zeros %+% brack(length(myceq)) %+% ";")

  if (sparse) {
    nzpos = which(nz_pot == TRUE, arr.ind = TRUE)
    nzpos = nzpos[order(nzpos[, 1]), ]
    ad_init = c(ad_init, "\t" %+% blanks(".jac_tmp", 25) %+% " = matrix(0.0, " %+% length(myceq) %+% ", " %+% length(myvars) %+% ")\n")
    if (cpp) {
      ad_init_cpp = c(ad_init_cpp, "\t" %+% blanks(cpp_mat %+% " _jac_tmp", 25) %+% " = " %+% cpp_mat_zeros %+% brack(length(myceq) %+% ", " %+% length(myvars)) %+% ";\n")
    }
  } else {
    ad_init = c(ad_init, "\t" %+% blanks(".jac", 25) %+% " = matrix(0.0, " %+% length(myceq) %+% ", " %+% length(myvars) %+% ")\n")
    if (cpp) ad_init_cpp = c(ad_init_cpp, "\t" %+% blanks(cpp_mat %+% " _jac", 25) %+% " = " %+% cpp_mat_zeros %+% brack(length(myceq) %+% ", " %+% length(myvars)) %+% ";\n")
  }

  nnn = length(myvars)

  if (cpp) ad_vars_cpp = c(ad_vars_cpp, "\t" %+% cpp_vec_ad %+% " " %+% paste0(myvars, collapse = ", ") %+% ", " %+% paste0(paste0("_eq_", seq_along(myceq)), collapse = ", ") %+% ";", "")

  for (jj in 1:nnn) {
    ad_vars = c(ad_vars, "\t" %+% blanks(myvars[jj], 25) %+% " = dual::dual(.ins[" %+% jj %+% "], replace(integer(" %+% nnn %+% "), " %+% jj %+% ", 1))")
    if (cpp) ad_vars_cpp = c(ad_vars_cpp, "\t" %+% blanks(myvars[jj] %+% ".value()", 25) %+% " = _ins(" %+% as.character(jj - 1) %+% ");")
  }

  if (cpp) {
    ad_vars_cpp = c(ad_vars_cpp, "")
    for (jj in 1:nnn) ad_vars_cpp = c(ad_vars_cpp, "\t" %+% blanks(myvars[jj] %+% ".derivatives()", 25) %+% " = " %+% cpp_vec_unit %+% brack(nnn %+% "," %+% as.character(jj - 1)) %+% ";")
  }

  for (ii in seq_along(myceq)) {
    if (annotate) {
      ad_text = c(ad_text, "\t# " %+% type %+% "_equation " %+% ii)
      if (cpp) ad_text_cpp = c(ad_text_cpp, "\t// " %+% type %+% "_equation " %+% ii)
    }
    ad_text = c(ad_text, "\t" %+% blanks(".eq_" %+% ii, 25) %+% " = " %+% myceq[ii])
    if (cpp) ad_text_cpp = c(ad_text_cpp, "\t" %+% blanks("_eq_" %+% ii, 25) %+% " = " %+% R2Cpp_expr(myceq[ii], TRUE) %+% ";")

    ad_resid = c(ad_resid, "\t" %+% blanks(".resid[" %+% ii %+% "]", 25) %+% " = .eq_" %+% ii %+% "@f")
    if (cpp) ad_resid_cpp = c(ad_resid_cpp, "\t" %+% blanks("_resid(" %+% as.character(ii - 1) %+% ")", 25) %+% " = _eq_" %+% ii %+% ".value();")

    if (sparse) {
      ad_jacob = c(ad_jacob, "\t" %+% blanks(".jac_tmp[" %+% ii %+% ",]", 25) %+% " = .eq_" %+% ii %+% "@grad")
      if (cpp) ad_jacob_cpp = c(ad_jacob_cpp, "\t" %+% blanks("_jac_tmp.row(" %+% as.character(ii - 1) %+% ")", 25) %+% " = _eq_" %+% ii %+% ".derivatives();")
    } else {
      ad_jacob = c(ad_jacob, "\t" %+% blanks(".jac[" %+% ii %+% ",]", 25) %+% " = .eq_" %+% ii %+% "@grad")
      if (cpp) ad_jacob_cpp = c(ad_jacob_cpp, "\t" %+% blanks("_jac.row(" %+% as.character(ii - 1) %+% ")", 25) %+% " = _eq_" %+% ii %+% ".derivatives();")
    }
  }

  if (sparse) {
    ad_jacob = c("", ad_jacob, paste0("\n\t.jac = t(.jac_tmp)[c(", paste0(which(t(nz_pot)), collapse = ","), ")]"))
    if (cpp) {
      ad_jacob_cpp = c("", ad_jacob_cpp, "\n\t" %+% cpp_veci %+% " _ind(" %+% sum(nz_pot) %+% ");\n\t" %+% blanks("_ind", 25) %+% " << " %+% paste0(which(t(nz_pot)) - 1, collapse = ",") %+% ";")
      ad_jacob_cpp = c(ad_jacob_cpp, "\t" %+% blanks(cpp_mat %+% " _jac_tmp2", 25) %+% " = _jac_tmp.transpose();")
      ad_jacob_cpp = c(ad_jacob_cpp, "\t" %+% blanks(cpp_vec %+% " _jac", 25) %+% " = _ind.unaryExpr(_jac_tmp2);")
    }
  }

  ad_str = c(ad_vars, "", ad_init, ad_text, "", ad_resid, ad_jacob, "")

  if (cpp) {
    # add parameters as C++ function arguments
    for (ii in seq_along(func_names)) {
      ad_text_cpp = strrepl(ad_text_cpp, "\\b" %+% func_names[ii] %+% "\\(", func_names[ii] %+% "(" %+% mathrepl(func_addparamargs[ii], ",", ", "))
    }

    ad_str_cpp = c(ad_vars_cpp, "", ad_init_cpp, ad_text_cpp, "", ad_resid_cpp, ad_jacob_cpp, "")
    attr(ad_str, "cpp") = ad_str_cpp
  }

  if (is.null(nzpos)) nzpos = integer(length = 0)

  ind_zero = which(colSums(nz_pot) == 0)

  return(list("ad_text" = ad_str, "ad_nzpos" = nzpos, "ad_ind_zero" = ind_zero))
}

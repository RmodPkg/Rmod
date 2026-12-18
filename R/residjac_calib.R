# generates symbolic resid and jacobian function of model system
genresjacfunc_calib = function(Rmodobj, usetempterms = TRUE, use.ad = FALSE, calib_blocks = TRUE, cache_Deriv = NULL) {

  mycode        = Rmodobj$vars$calib_namecode
  myceqr        = Rmodobj$model$calib_str      # characteristic equations: resid
  myceqj        = Rmodobj$model$calib_full_str # characteristic equations: jacob
  myvars        = Rmodobj$calib$unknowns
  myparamscode  = Rmodobj$params$calib_namecode
  myfuncs       = Rmodobj$func$full_str
  addparamargs  = Rmodobj$func$addparamargs
  int_info      = Rmodobj[["integrate"]]
  has_int       = !is.null(int_info) && length(int_info[["targets"]]) > 0
  annotate      = Rmodobj$option$annotate

  calib_dr = if (has_int) {
    int_build_drule(int_info[["targets"]], int_info[["formals"]], int_info[["addparamargs"]], full = TRUE)
  } else {
    list("drule" = Deriv::drule, "specs" = list())
  }
  all_addparamargs = if (has_int) int_addparamargs_for_specs(calib_dr[["specs"]], int_info[["addparamargs"]]) else addparamargs

  use_cache_Deriv = !is.null(cache_Deriv)

  if (use_cache_Deriv) {
    hashfuncstr = md5(paste0(c(if (is.null(myfuncs)) "" else sortN(myfuncs), hash_drule(calib_dr[["drule"]])), collapse = "\n"))
  } else {
    hashfuncstr = NULL
  }

  mycodefull = rbind(mycode, myparamscode)

  # load functions to memory
  temp_env = new.env()
  assign(".use_interm_terms", Rmodobj[["option"]][["use_interm_terms"]], envir = temp_env)
  if (has_int) assign(".Rmod_drule", calib_dr[["drule"]], envir = temp_env)
  for (myfunc in myfuncs) eval(parse(text = myfunc), temp_env)

  myceqr  = rennamecode(myceqr, mycode, TRUE)
  myceqr  = rennamecode(myceqr, myparamscode, TRUE)
  myceqr  = niceeq(myceqr)

  myceqj  = rennamecode(myceqj, mycode, TRUE)
  myceqj  = rennamecode(myceqj, myparamscode, TRUE)

  nz_pot = findnonzero(myceqj, myvars)

  if (use.ad) noderiv_chk(myceqj, myvars, myfuncs, temp_env, drule = calib_dr[["drule"]], int_specs = calib_dr[["specs"]])

  # add dependence through potentially slack equations to nz_pot
  if (nrow(Rmodobj$vars$bounds) > 0) {
    keys = Rmodobj$vars$names_unsorted_unrolled
    keys$code = mycode$code[match(mycode$calib_name, keys$calib_name)]

    calib_targets = setdiff(Rmodobj$calib$unknowns_raw, Rmodobj$vars$names_unrolled$calib_name)
    if (length(myceqj) != (nrow(keys) + length(calib_targets))) stop("Number of unrolled equations and variables not aligned!") # this should never throw

    calib_bounds = bounds2calib(Rmodobj$vars$bounds, keys, "code")

    if (any(is.na(calib_bounds))) stop("Inconsistent bounds.") # this should never throw

    for (i in seq_len(nrow(calib_bounds))) {
      nz_pot[match(calib_bounds[i, "slack.eq"], keys$calib_name), which(calib_bounds[i, "var"] == colnames(nz_pot))] = TRUE
    }
  }

  part   = sccpart(nz_pot, calib_blocks)
  npart  = length(part)

  text_p   = list()

  for (i in seq_len(npart)) {

    rowind        = part[[i]]$rowind
    colind        = part[[i]]$colind

    tmp_myceqj    = myceqj[rowind]
    names(tmp_myceqj) = paste("calib_equation", rowind)

    tmp_myceqr    = myceqr[rowind]
    names(tmp_myceqr) = paste("calib_equation", rowind)

    tmp_myvars    = myvars[colind]

    tmp_nz_pot    = as.matrix(nz_pot[rowind, colind])

    tmp_text  = paste0("calib_func", i, " = function(.ins, .compJac = TRUE) {\n")
    ins_vars  = paste0("\t", blanks(rennamecode(tmp_myvars, rbind(mycode, myparamscode), FALSE), 25), " <<- .ins[", seq_along(tmp_myvars), "]")

    if (use.ad) {

      tmp_loc   = match(tmp_myvars, mycodefull[, "code"])
      tmp_myvars_names = mycodefull[tmp_loc, "calib_name"]

      tmp_text  = c(tmp_text, genad_calib(tmp_myceqr, tmp_myvars, tmp_myvars != tmp_myvars_names, annotate))
      tmp_text  = c(tmp_text, ins_vars, "\n\treturn(.resid)\n}")
      tmp_text  = rennamecode(tmp_text, mycode[!(mycode$code %in% tmp_myvars), ], FALSE)
      tmp_text  = rennamecode(tmp_text, myparamscode[!(myparamscode$code %in% tmp_myvars), ], FALSE)

    } else {

      tmp_text  = c(tmp_text, ins_vars, "")
      tmp_text  = c(tmp_text, genresid_calib(tmp_myceqr, tmp_myvars, annotate))
      tmp_text  = c(tmp_text, "\n\tif (.compJac) {\n")
      tmp_text  = c(tmp_text, genjacob_calib(tmp_myceqj, tmp_myvars, tmp_nz_pot, usetempterms, annotate, all_addparamargs,
                                             cache_Deriv, hashfuncstr, envir = temp_env, drule = calib_dr[["drule"]]))
      tmp_text  = c(tmp_text, paste0("\t", blanks("attr(.resid, \"jac\")", 25), " = .jac"), "\n\t}", "\n\treturn(.resid)\n}")
      tmp_text  = rennamecode(tmp_text, mycode, FALSE)
      tmp_text  = rennamecode(tmp_text, myparamscode, FALSE)

    }

    text_p[[i]]   = tmp_text

  }

  int_derivs = if (!use.ad && has_int) {
    int_materialize_derivs(unlist(text_p), calib_dr[["specs"]], temp_env, calib_dr[["drule"]],
                           cache.exp = usetempterms, full = TRUE, all_addparamargs = all_addparamargs)
  } else {
    NULL
  }

  return(list("text" = text_p, "partinfo" = part, "int_derivs" = int_derivs))
}


# generates residuals of model system
genresid_calib = function(myceq, myvars, annotate = TRUE) {

  text = "\t" %+% blanks(".resid", 25) %+% " = rep(NA, " %+% length(myceq) %+% ")\n"

  for (ii in seq_along(myceq)) {
    if (annotate) text = c(text, "\t# " %+% names(myceq)[ii])
    text = c(text, "\t" %+% blanks(".resid[" %+% ii %+% "]", 25) %+% " = " %+% myceq[ii])
  }

  return(text)
}

genjacob_calib = function(myceq, myvars, nz_pot, usetempterms = TRUE, annotate = TRUE, addparamargs, cache_Deriv = NULL, hashfuncstr, envir, drule = Deriv::drule) {

  jacob_str   = NULL
  terms_name  = NULL
  terms_value = NULL
  terms_str   = NULL
  mm          = 0 # temporary terms counter

  for (ii in seq_along(myceq)) {

    myceq_current = myceq[ii]

    for (jj in seq_along(myvars)) {

      if (nz_pot[ii, jj]) {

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

        if (annotate) {
          tmp_annotate = "derivative of " %+% names(myceq_current) %+% " w.r.t. " %+% myvars[jj]
          jacob_str    = c(jacob_str, "\t# " %+% tmp_annotate)
        }

        jacob_str = c(jacob_str, paste0("\t", blanks(paste0(".jac[", ii, ",", jj, "]"), 25), " = ", temp_derivat))
      }
    }
  }

  if (!is.null(terms_name)) {
    terms_str = paste0("\t", blanks(terms_name, 25), " = ", terms_value)
  }

  jac_init = "\t" %+% blanks(".jac", 25) %+% " = matrix(0.0, " %+% length(myceq) %+% ", " %+% length(myvars) %+% ");\n"
  jacob_str = c(jac_init, if (!is.null(terms_str)) c(terms_str, ""), jacob_str, "")
  jacob_str = full2normdef(jacob_str, addparamargs) # no cpp

  return(jacob_str)
}

# generates resid and jacobian (automatic differentiation) of model system
genad_calib = function(myceq, myvars, keeplocal, annotate = TRUE) {

  ad_str       = NULL
  ad_vars      = NULL
  ad_text      = NULL
  ad_init      = NULL
  ad_resid     = NULL
  ad_jacob     = NULL

  ad_init = c(ad_init, "\t" %+% blanks(".resid", 25) %+% " = rep(NA, " %+% length(myceq) %+% ")")
  ad_init = c(ad_init, "\t" %+% blanks(".jac", 25) %+% " = matrix(0.0, " %+% length(myceq) %+% ", " %+% length(myvars) %+% ")\n")

  nnn = length(myvars)

  assign_symbol = ifelse(keeplocal, " =  ", " <<-")

  for (jj in 1:nnn) {
    ad_vars = c(ad_vars, "\t" %+% blanks(myvars[jj], 25) %+% assign_symbol[jj] %+% " dual::dual(.ins[" %+% jj %+% "], replace(integer(" %+% nnn %+% "), " %+% jj %+% ", 1))")
  }

  for (ii in seq_along(myceq)) {
    if (annotate) ad_text = c(ad_text, "\t# " %+% names(myceq)[ii])
    ad_text  = c(ad_text, "\t" %+% blanks(".eq_" %+% ii, 25) %+% " = " %+% myceq[ii])
    ad_resid = c(ad_resid, "\t" %+% blanks(".resid[" %+% ii %+% "]", 25) %+% " = .eq_" %+% ii %+% "@f")
    ad_jacob = c(ad_jacob, "\t" %+% blanks(".jac[" %+% ii %+% ",]", 25) %+% " = .eq_" %+% ii %+% "@grad")
  }

  ad_str = c(ad_vars, "", ad_init, ad_text, "", ad_resid, "", ad_jacob, "\n\tif (.compJac) {\n", paste0("\t", blanks("attr(.resid, \"jac\")", 25), " = .jac"), "\n\t}\n")

  return(ad_str)
}

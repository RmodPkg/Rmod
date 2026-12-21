# ++++++++++++++++++++++++++++ gencode functions +++++++++++++++++++++++++++++ #
# put functions related to code generation from Rmod-object
# Note: use '\n' only at the end of a line string!

# converts a data.frame to R code
df2file = function(mydf) {

  # non-empty df
  nedf = (nrow(mydf) > 0)

  out = "data.frame("

  for (i in seq_along(mydf)) {

    if (nedf) {
      entry = paste0("\"", names(mydf)[i], "\"=c(")
    } else {
      entry = paste0("\"", names(mydf)[i], "\"=")
    }

    if (is.integer(mydf[, i])) {
      if (nedf) {
        entry = paste0(entry, paste0(paste0(mydf[, i], sep = "L"), collapse = ","))
      } else {
        entry = paste0(entry, "integer(0)")
      }
    } else if (is.double(mydf[, i])) {
      if (nedf) {
        entry = paste0(entry, paste0(mydf[, i], collapse = ","))
      } else {
        entry = paste0(entry, "numeric(0)")
      }
    } else if (is.logical(mydf[, i])) {
      if (nedf) {
        entry = paste0(entry, paste0(mydf[, i], collapse = ","))
      } else {
        entry = paste0(entry, "logical(0)")
      }
    } else { # character
      if (nedf) {
        entry = paste0(entry, paste0(mydf[, i], collapse = ","))
      } else {
        entry = paste0(entry, "character(0)")
      }
    }

    if (nedf) entry = paste0(entry, ")")
    if (i < length(mydf)) entry = paste0(entry, ",")
    out = paste0(out, entry)
  }

  out = paste0(out, ")")

  return(out)
}

# find potentially non-zero elements
findnonzero = function(strvec, termvec) {

  nrow = length(strvec)
  ncol = length(termvec)

  out = matrix(FALSE, nrow, ncol)
  colnames(out) = termvec

  for (i in 1:ncol) {
    out[, i] = strdet(strvec, "\\b" %+% termvec[i])
  }

  return(out)
}

# generates initialization of variables and parameters
geninit = function(Rmodobj) {

  text = NULL

  pelems = rbind(Rmodobj$vars$pelems, Rmodobj$params$pelems)

  # TODO: insert "tend" as variable instead of already evaluated
  #       - insert Rmoddata$ also before tend in e.g. zeros()
  #       - fundamental issue: how to deal with changes to tend after model is loaded?
  #         - probably requires checks in dynsolve() etc, that forces user to re-load or recalibrate model

  text = c(text, blanks("tend") %+% "<<- 0L")

  for (ii in seq_len(nrow(pelems))) {

    tmp_dims = unlist(pelems[ii, "dims"])

    if (pelems[ii, "time"]) {
      if (pelems[ii, "pelems"] == 1) {
        text_tmp = blanks(pelems[ii, "name"]) %+% "<<- zeros(" %+% Rmodobj$model$tend %+% ")"
        text_tmp = c(text_tmp, blanks(pelems[ii, "calib_name"]) %+% "<<- 0.0")
      } else if (length(tmp_dims) == 1) {
        text_tmp = blanks(pelems[ii, "name"]) %+% "<<- zeros(" %+% paste0(paste0(tmp_dims, collapse = ", "), ", ") %+% Rmodobj$model$tend %+% ")"
        text_tmp = c(text_tmp, blanks(pelems[ii, "calib_name"]) %+% "<<- rep(0.0, " %+% tmp_dims %+% ")")
      } else {
        text_tmp = blanks(pelems[ii, "name"]) %+% "<<- zeros(" %+% paste0(paste0(tmp_dims, collapse = ", "), ", ") %+% Rmodobj$model$tend %+% ")"
        text_tmp = c(text_tmp, blanks(pelems[ii, "calib_name"]) %+% "<<- zeros(" %+% paste0(tmp_dims, collapse = ", ") %+% ")")
      }
    } else {
      if (pelems[ii, "pelems"] == 1) {
        text_tmp = blanks(pelems[ii, "name"]) %+% "<<- 0.0"
      } else if (length(tmp_dims) == 1) {
        text_tmp = blanks(pelems[ii, "name"]) %+% "<<- rep(0.0, " %+% pelems[ii, "pelems"] %+% ")"
      } else {
        text_tmp = blanks(pelems[ii, "calib_name"]) %+% "<<- zeros(" %+% paste0(tmp_dims, collapse = ", ") %+% ")"
      }
    }

    text = c(text, text_tmp)
  }

  return(text |> sortN())
}

# generates initialization function of variables and parameters
geninitfunc = function(Rmodobj) mathrepl(paste0("Rmoddata$", geninit(Rmodobj)), "<<-", "=")

# generates initialization function of variables and parameters for C++ package
geninitfunc_cpp = function(Rmodobj) {

  text = "#' @export\ninit = function(envir = parent.frame()) {\n"
  text = c(text, paste0(blanks("Rmoddata", 21), "= list()"))

  text = c(text, geninitfunc(Rmodobj), "")

  text = c(text, "[[INSERT_RMODCTRL]]", "") # not available yet, replace later

  funcs = c(Rmodobj[["func"]][["names"]], Rmodobj[["integrate"]][["internal_funcs"]])

  if (length(funcs) > 0) {
    for (func in funcs) {
      text = c(text, blanks("environment(" %+% func %+% ")", 21) %+% "= envir; assign(\"" %+% func %+% "\", " %+% func %+% ", envir = envir)")
    }
    text = c(text, "")
  }

  text = c(text,

"unpacks(Rmoddata, envir = envir)
assign(\"Rmoddata\", Rmoddata, envir = envir)
assign(\"Rmodctrl\", Rmodctrl, envir = envir)
assign(\"Rmodfunc\", Rmodfunc, envir = envir)
assign(\".useCpp\", TRUE, envir = envir)
assign(\".ssC\", .ssC, envir = envir);",

if (Rmodobj$model$is_dynamic) "assign(\".dynsolveC\", .dynsolveC, envir = envir)
assign(\".extendpathC\", .extendpathC, envir = envir)
assign(\".stochsimC\", .stochsimC, envir = envir)",

"\n}\n")

  return(text)
}

# generates initialization script of variables and parameters
geninitscript = function(Rmodobj) {

  text = mathrepl(geninit(Rmodobj), "<<-", "=")

  text = c("", text, "", "[[INSERT_RMODCTRL]]", "") # not available yet, replace later

  return(text)
}

# generates initialization of calib-only parameters (declared in 'calib' but not used in 'model')
geninit_calib = function(Rmodobj) {

  pelems = Rmodobj[["params"]][["calib_only_pelems"]]
  text   = character(0)

  for (ii in seq_len(NROW(pelems))) {

    tmp_dims = unlist(pelems[ii, "dims"])

    if (identical(as.numeric(tmp_dims), 0)) {
      text_tmp = pelems[ii, "name"] %+% " = 0.0"
    } else if (length(tmp_dims) == 1) {
      text_tmp = pelems[ii, "name"] %+% " = rep(0.0, " %+% tmp_dims %+% ")"
    } else {
      text_tmp = pelems[ii, "name"] %+% " = array(0.0, dim = c(" %+% paste0(tmp_dims, collapse = ", ") %+% "))"
    }

    text = c(text, text_tmp)
  }

  return(text |> sortN())
}

# generates initialization of variables and parameters for C++ dataframe
geninitcppvars = function(Rmodobj) {

  pelems   = rbind(Rmodobj$vars$pelems, Rmodobj$params$pelems)

  cpp_array = Cpp_resources[["array"]]

  vars_df = data.frame("name" = character(0), "type" = character(0), "dim" = character(0), "rank" = integer(0), "time" = logical(0))

  for (ii in seq_len(nrow(pelems))) {

    tmp_dims = unlist(pelems[ii, "dims"])

    if (pelems[ii, "time"]) {
      if (pelems[ii, "pelems"] == 1) {

        vars_df = rbind(vars_df, data.frame("name" = pelems[ii, "name"],
                                            "type" = cpp_array |> mathrepl0("RANK", "2"),
                                            "dim" = "{1}",
                                            "rank" = 2,
                                            "time" = TRUE))

        vars_df = rbind(vars_df, data.frame("name" = pelems[ii, "calib_name"],
                                            "type" = "double",
                                            "dim" = "{1}",
                                            "rank" = 0,
                                            "time" = FALSE))
      } else {

        vars_df = rbind(vars_df, data.frame("name" = pelems[ii, "name"],
                                            "type" = cpp_array |> mathrepl0("RANK", as.character(length(tmp_dims) + 1)),
                                            "dim" = "{" %+% paste0(tmp_dims, collapse = ", ") %+% "}",
                                            "rank" = length(tmp_dims) + 1,
                                            "time" = TRUE))

        vars_df = rbind(vars_df, data.frame("name" = pelems[ii, "calib_name"],
                                            "type" = cpp_array |> mathrepl0("RANK", as.character(length(tmp_dims))),
                                            "dim" = "{" %+% paste0(tmp_dims, collapse = ", ") %+% "}",
                                            "rank" = length(tmp_dims),
                                            "time" = FALSE))
      }

    } else {

      if (pelems[ii, "pelems"] == 1) {

        vars_df = rbind(vars_df, data.frame("name" = pelems[ii, "name"],
                                            "type" = "double",
                                            "dim" = "{1}",
                                            "rank" = 0,
                                            "time" = FALSE))

      } else {

        vars_df = rbind(vars_df, data.frame("name" = pelems[ii, "name"],
                                            "type" = cpp_array |> mathrepl0("RANK", as.character(length(tmp_dims))),
                                            "dim" = "{" %+% paste0(tmp_dims, collapse = ", ") %+% "}",
                                            "rank" = length(tmp_dims),
                                            "time" = FALSE))

      }
    }
  }

  vars_df = rbind(vars_df, data.frame("name" = "tend", "type" = "int", "dim" = "{1}", "rank" = 0, "time" = FALSE)) |> sortdf()

  return(vars_df)
}

# generates initialization of variables and parameters for C++ files
geninitcpp = function(Rmodobj) {

  vars_df     = geninitcppvars(Rmodobj)

  regexlabel  = function(label) "(\\s*)//\\s*\\[\\[Rmod::" %+% label %+% "\\]\\]"
  labelrepl   = function(txt, label) strrepl(txt,
                                             regexlabel(substitute(label)),
                                             paste0("\\1", label, collapse = "\n"))

  # [[Rmod::var_init]]
  var_init = paste0(blanks(vars_df[, "type"], 28), vars_df[, "name"], ";")

  # [[Rmod::tensor_resize]]
  rank_max = 2:max(2, max(vars_df[, "rank"]))
  tensor_resize = character(length(rank_max))
  ii = 0
  for (jj in rank_max) {
    tensor_resize[{ii = ii + 1}] = paste0("else if constexpr(Rank == ", jj, ") tensor.resize(",
                                         paste0("dims[", 0:(jj - 1), "]", collapse = ", "), ");")
  }

  # [[Rmod::hardcoded_dims]]
  hardcoded_dims = paste0("{ ", blanks("\"" %+% vars_df[, "name"] %+% "\",", 20), "{", vars_df[, "dim"], ", ", ifelse(vars_df[, "time"], "true", "false"), "} },")

  # [[Rmod::var_assign]]
  var_assign = paste0(blanks("vars." %+% vars_df[, "name"], 40), " = " %+%
                        ifelse((vars_df[, "rank"] - vars_df[, "time"]) > 0,
                          paste0("toTensor<", vars_df[, "rank"], ">"),
                          paste0("Rcpp::as<", vars_df[, "type"], ">")) %+%
                        paste0("(InData[\"", vars_df[, "name"], "\"]);"))

  # [[Rmod::var_assign_pImpl]]
  var_assign_pImpl = paste0(blanks("pImpl->vars." %+% vars_df[, "name"], 40), " = " %+%
                            ifelse((vars_df[, "rank"] - vars_df[, "time"]) > 0,
                                   paste0("toTensor<", vars_df[, "rank"], ">"),
                                   paste0("Rcpp::as<", vars_df[, "type"], ">")) %+%
                            paste0("(InData[\"", vars_df[, "name"], "\"]);"))

  # [[Rmod::map_assign]]
  map_assign = paste0(blanks(paste0("var_map[\"", vars_df[, "name"], "\"]"), 40),
                      " = &vars.",
                      vars_df[, "name"],
                      ";")

  # [[Rmod::map_buffer_assign]]
  map_buffer_assign = paste0(blanks(paste0("var_map[\"", vars_df[(vars_df[, "rank"] - vars_df[, "time"]) > 0, "name"] %+% ".buffer", "\"]"), 40),
                             " = vars.",
                             vars_df[(vars_df[, "rank"] - vars_df[, "time"]) > 0, "name"],
                             ".data();")

  # [[Rmod::map_buffer_assign_pImpl]]
  map_buffer_assign_pImpl = paste0(blanks(paste0("pImpl->var_map[\"", vars_df[(vars_df[, "rank"] - vars_df[, "time"]) > 0, "name"] %+% ".buffer", "\"]"), 40),
                                   " = pImpl->vars.",
                                   vars_df[(vars_df[, "rank"] - vars_df[, "time"]) > 0, "name"],
                                   ".data();")

  # [[Rmod::toRcppList]]
  toRcppList = paste0(blanks(paste0("InData[\"", vars_df[, "name"], "\"]"), 40),
                      " = ",
                      ifelse((vars_df[, "rank"] - vars_df[, "time"]) > 0,
                        "fromTensor(vars." %+% vars_df[, "name"] %+% ", InData[\"" %+% vars_df[, "name"] %+% "\"])",
                        "vars." %+% vars_df[, "name"]),
                      ";")

  # [[Rmod::toRcppList_pImpl]]
  toRcppList_pImpl = paste0(blanks(paste0("InData[\"", vars_df[, "name"], "\"]"), 40),
                            " = ",
                            ifelse((vars_df[, "rank"] - vars_df[, "time"]) > 0,
                                   "fromTensor(pImpl->vars." %+% vars_df[, "name"] %+% ", InData[\"" %+% vars_df[, "name"] %+% "\"])",
                                   "pImpl->vars." %+% vars_df[, "name"]),
                            ";")

  # data.h
  text_data_h = Cpp_resources[["data_h"]] |> labelrepl(var_init)

  # data.h - pimpl
  text_data_pimpl_h = Cpp_resources[["data_pimpl_h"]]

  # data.cpp
  text_data_cpp = Cpp_resources[["data_cpp"]] |>
    labelrepl(tensor_resize) |>
    labelrepl(var_init) |>
    labelrepl(hardcoded_dims) |>
    labelrepl(var_assign) |>
    labelrepl(map_assign) |>
    labelrepl(map_buffer_assign) |>
    labelrepl(toRcppList)

  # data.cpp - pimpl
  text_data_pimpl_cpp = Cpp_resources[["data_pimpl_cpp"]] |>
    labelrepl(tensor_resize) |>
    labelrepl(var_init) |>
    labelrepl(hardcoded_dims) |>
    labelrepl(var_assign_pImpl) |>
    labelrepl(map_buffer_assign_pImpl) |>
    labelrepl(map_assign) |>
    labelrepl(map_buffer_assign) |>
    labelrepl(toRcppList_pImpl)

  # unpack.h
  text_unpack_h = paste0("auto& ", blanks(vars_df[, "name"], 25), " = Rmoddata.vars.", vars_df[, "name"], ";")

  # unpack.h - pimpl
  text_unpack_pimpl_h = paste0("auto& ", blanks(vars_df[, "name"], 25), " = *static_cast<", vars_df[, "type"], "*>(Rmoddata[\"", vars_df[, "name"], "\"]);")

  return(list("data.h" = text_data_h, "data_pimpl.h" = text_data_pimpl_h, "data.cpp" = text_data_cpp, "data_pimpl.cpp" = text_data_pimpl_cpp, "unpack.h" = text_unpack_h, "unpack_pimpl.h" = text_unpack_pimpl_h))
}

# converts user defined functions from R to C++
genuserfunccpp = function(Rmodobj) {

  temp_env = new.env()
  assign(".use_interm_terms", Rmodobj$option$use_interm_terms, envir = temp_env)
  funcout = NULL

  int_info = Rmodobj[["integrate"]]
  has_int  = !is.null(int_info) && length(int_info[["targets"]]) > 0
  all_addp = if (has_int) int_info[["addparamargs"]] else Rmodobj[["func"]][["addparamargs"]]

  if (has_int) {
    mod_dr = int_build_drule(int_info[["targets"]], int_info[["formals"]], int_info[["addparamargs"]], full = FALSE)
    assign(".Rmod_drule", mod_dr[["drule"]], envir = temp_env)
    for (s in c(int_info[["deriv_cpp_str"]], int_info[["wrapper_str"]])) eval(parse(text = s), envir = temp_env)
  }

  if (length(Rmodobj$func$str) > 0) {
    for (ii in seq_along(Rmodobj$func$str)) {
      eval(parse(text = Rmodobj$func$str[ii]), envir = temp_env)
      funcout = c(funcout,
                  funcR2cpp(Rmodobj$func$names[ii],
                            unlist(strsplit(nospaces(Rmodobj$func$addparamargs[ii]), ",")),
                            all_addp,
                            c(Rmodobj$vars$names, Rmodobj$func$names),
                            AD = Rmodobj$option$use.ad,
                            envir = temp_env),
                  "")
    }
  }

  if (has_int) {
    for (ii in seq_along(int_info[["deriv_cpp_str"]])) {
      df_nm = int_info[["deriv_cpp_names"]][ii]
      funcout = c(funcout,
                  funcR2cpp(df_nm,
                            unlist(strsplit(nospaces(all_addp[[df_nm]]), ",")),
                            all_addp,
                            c(Rmodobj$vars$names, Rmodobj$func$names, int_info[["deriv_cpp_names"]]),
                            AD = Rmodobj$option$use.ad,
                            envir = temp_env),
                  "")
    }

    for (fn in int_info[["cpp_targets"]]) {
      addp_vec = if (nchar(all_addp[[fn]]) > 0) unlist(strsplit(nospaces(all_addp[[fn]]), ",")) else character(0)
      funcout = c(funcout, int_wrapper_cpp(fn, int_info[["formals"]][[fn]], addparams = addp_vec, AD = Rmodobj$option$use.ad), "")
    }
  }

  # define and prototypes at the top
  funcproto = funcout[strdet(funcout, "^\\s*(template|inline)")] %+% ";"
  funcout = c(funcproto, "", funcout)

  return(funcout)
}

# converts a loaded function to a function definition as string
# either pass the function or the function name as string
# in any case the function has to be in the same environment as the func2str-call
func2str = function(f, prefix = NULL, envir = parent.frame()) {

  if (is.character(f)) {
    fname = f
    f = get(f, envir = envir)
  } else {
    fname = as.character(substitute(f))
  }

  temp  = as.character(deparse(f, width.cutoff = 500L))

  fname = fname[length(fname)]
  if (mathdet(fname, "%")) fname = paste0("\"", fname, "\"")
  temp[1] = paste0(prefix, fname, " = ", temp[1])

  temp2 = temp[2]
  temp2 = gsub("^\\s*", "", temp2)
  temp2 = gsub("\\s*$", "", temp2)

  if ((length(temp) > 1) && (temp2 != "{")) temp = paste0(temp, collapse = "\n")

  return(temp)
}

# converts a list object to R code
list2file = function(mylist) {

  lname = substitute(mylist)
  lname = lname[length(lname)]
  out = paste0(lname, " = list()\n")

  return(aligneq(c(out, list2file_(mylist, lname))))
}

# (internal) converts a list object to R code
list2file_ = function(mylist, myname = NULL) {

  if (is.null(myname)) myname = substitute(mylist)
  childnames = names(mylist)

  out   = NULL

  for (i in seq_along(mylist)) {

    if (is.null(childnames[i])) {
      prefix = paste0(myname, "[[", i, "]]")
    } else {
      prefix = paste0(myname, "$", childnames[i])
    }

    if (is.list(mylist[[i]]) && !is.data.frame(mylist[[i]])) {

      out = c(out, paste0(myname, "$", list2file_(mylist[[i]], childnames[i])))

    } else {

      # singleton or vector
      if (length(mylist[[i]]) <= 1) {

        if (length(mylist[[i]]) == 0) {
          if (is.integer(mylist[[i]])) {
            out = c(out, paste0(prefix, " = integer(0)"))
          } else if (is.double(mylist[[i]])) {
            out = c(out, paste0(prefix, " = numeric(0)"))
          } else if (is.logical(mylist[[i]])) {
            out = c(out, paste0(prefix, " = logical(0)"))
          } else { # character or NULL
            out = c(out, paste0(prefix, " = character(0)"))
          }
        } else if (is.integer(mylist[[i]])) {
          out = c(out, paste0(prefix, " = ", if (is.null(names(mylist[[i]]))) paste0(mylist[[i]], "L") else paste0("c(\"", names(mylist[[i]]), "\"=", mylist[[i]], "L)")))
        } else if (is.double(mylist[[i]])) {
          out = c(out, paste0(prefix, " = ", if (is.null(names(mylist[[i]]))) mylist[[i]] else paste0("c(\"", names(mylist[[i]]), "\"=", mylist[[i]], ")")))
        } else if (is.logical(mylist[[i]])) {
          out = c(out, paste0(prefix, " = ", if (is.null(names(mylist[[i]]))) mylist[[i]] else paste0("c(\"", names(mylist[[i]]), "\"=", mylist[[i]], ")")))
        } else { # character
          out = c(out, paste0(prefix, " = \"", if (is.null(names(mylist[[i]]))) paste0(mylist[[i]], "\"") else paste0("c(\"", names(mylist[[i]]), "\"=", mylist[[i]], "\")")))
        }

      } else {

        if (is.data.frame(mylist[[i]])) {
          out = c(out, paste0(prefix, " = ", df2file(mylist[[i]])))
        } else if (is.integer(mylist[[i]])) {
          if (is.matrix(mylist[[i]])) {
            out = c(out, paste0(prefix, " = matrix(c(", paste0(mylist[[i]], collapse = "L,"), "L), nrow = ", nrow(mylist[[i]]), ", ncol = ", ncol(mylist[[i]]), ")"))
          } else {
            out = c(out, paste0(prefix, " = c(", paste0(mylist[[i]], collapse = "L,"), "L)"))
          }
        } else if (is.double(mylist[[i]])) {
          if (is.matrix(mylist[[i]])) {
            out = c(out, paste0(prefix, " = matrix(c(", paste0(mylist[[i]], collapse = ","), "), nrow = ", nrow(mylist[[i]]), ", ncol = ", ncol(mylist[[i]]), ")"))
          } else {
            if (!is.null(names(mylist[[i]]))) {
              out = c(out, paste0(prefix, " = c(", paste0("\"", names(mylist[[i]]), "\"=", mylist[[i]], collapse = ","), ")"))
            } else {
              out = c(out, paste0(prefix, " = c(", paste0(mylist[[i]], collapse = ","), ")"))
            }
          }
        } else if (is.logical(mylist[[i]])) {
          if (is.matrix(mylist[[i]])) {
            out = c(out, paste0(prefix, " = matrix(c(", paste0(mylist[[i]], collapse = ","), "), nrow = ", nrow(mylist[[i]]), ", ncol = ", ncol(mylist[[i]]), ")"))
          } else {
            out = c(out, paste0(prefix, " = c(", paste0(mylist[[i]], collapse = ","), ")"))
          }
        } else { # character
          out = c(out, paste0(prefix, " = c(\"", paste0(mylist[[i]], collapse = "\",\""), "\")"))
        }
      }
    }

  }
  return(out)
}

# load all relevant data from Rmodobj-list-object to memory
Rmodobj2mem = function(Rmodobj, cpp = FALSE, standalone = FALSE, verbose, envir) {

  if (cpp) {

    Rmodobj2cpp_onthefly(Rmodobj, standalone, verbose, envir)
    assign(".useCpp", TRUE, envir = envir)

  } else {

    if (exists(".useCpp", envir = envir)) assign(".useCpp", FALSE, envir = envir)

  }

  # load init function to memory
  Rmoddata = list()
  eval(parse(text = Rmodobj$eval$init))
  if (cpp) assign("Rmoddata", Rmoddata, envir = envir)
  unpacks(Rmoddata, envir = envir)

  # load func functions to memory
  assign(".use_interm_terms", Rmodobj$option$use_interm_terms, envir = envir)

  # functions supporting dual numbers via Deriv::drule (automatic differentiation in R)
  tmp_dual_lift = gen_dual_lift_Rmodobj(Rmodobj, envir = envir)
  if (length(tmp_dual_lift) > 0) eval(parse(text = tmp_dual_lift, keep.source = FALSE), envir = envir)

  # numerical integration helper and wrappers (if integrate() is used)
  tmp_int_code = gen_int_Rmodobj(Rmodobj)
  if (length(tmp_int_code) > 0) eval(parse(text = tmp_int_code, keep.source = FALSE), envir = envir)

  if (length(Rmodobj$func$str) > 0) {
    int_info = Rmodobj[["integrate"]]
    set_drule = !is.null(int_info) && length(int_info[["targets"]]) > 0 && any(strdet(Rmodobj[["func"]][["str"]], "\\bpartial\\s*\\("))
    if (set_drule) {
      mod_dr = int_build_drule(int_info[["targets"]], int_info[["formals"]], int_info[["addparamargs"]], full = FALSE)
      assign(".Rmod_drule", mod_dr[["drule"]], envir = envir)
      on.exit(if (exists(".Rmod_drule", envir = envir, inherits = FALSE)) rm(list = ".Rmod_drule", envir = envir), add = TRUE)
    }
    eval(parse(text = Rmodnamespace(Rmodobj$func$str), keep.source = FALSE), envir = envir)
  }

  # load parameters to memory
  if (length(Rmodobj$eval$init_calib) > 0) eval(parse(text = Rmodobj$eval$init_calib), envir = envir)
  eval(parse(text = Rmodobj$calib$value), envir = envir)

  assign("tend", Rmodobj$model$tend, envir = envir)

  Rmodfunc = list()

  for (i in seq_along(Rmodobj$eval$calib_func)) {
    eval(parse(text = Rmodobj$eval$calib_func[[i]], keep.source = TRUE), envir = envir)
    fname = paste0("calib_func", i)
    Rmodfunc[[fname]] = get(fname, envir = envir)
    rm(list = fname, envir = envir)
  }

  eval(parse(text = Rmodobj$eval$ss_func, keep.source = TRUE), envir = envir); Rmodfunc$ss_func = get("ss_func", envir = envir)
  rm(list = "ss_func", envir = envir)

  if (Rmodobj$model$is_dynamic) {
    eval(parse(text = Rmodobj$eval$dyn_func, keep.source = TRUE), envir = envir)
    Rmodfunc$dyn_func = get("dyn_func", envir = envir)
    rm(list = "dyn_func", envir = envir)
  }

  assign("Rmodfunc", Rmodfunc, envir = envir)
  assign("Rmodctrl", Rmodobj$Rmodctrl, envir = envir)

}

# checks that Rcpp and RcppEigen (>= 0.3.4) are installed
check_rcpp_deps = function(action) {
  if (!requireNamespace("Rcpp", quietly = TRUE) ||
      !requireNamespace("RcppEigen", quietly = TRUE) ||
      packageVersion("RcppEigen") < "0.3.4") {
    stoperr("dependencies", paste0(action, " requires the 'Rcpp' and the 'RcppEigen (>=0.3.4)' packages!\n"))
  }
}

# determines whether the precompiled static Rmod library can be used
resolve_librmod = function(standalone, verbose = TRUE) {
  if (standalone) return(FALSE)

  loc     = system.file("precomplib", package = "Rmod")
  libname = if (Sys.info()["sysname"] == "Windows") "librmod.lib" else "librmod.a"
  if (!file.exists(file.path(loc, libname))) {
    if (verbose) cli::cli_alert_info("No precompiled Rmod library found [to generate run 'precompile()'].")
    return(FALSE)
  }
  if (!precomp_is_current(file.path(loc, "librmod_meta.rds"))) {
    if (verbose) cli::cli_alert_warning("Precompiled Rmod library is outdated and will be ignored [re-run 'precompile()' to update].")
    return(FALSE)
  }
  return(TRUE)
}

# collects C++ headers, function bodies, and Boost dependency metadata for an Rmod object
prep_cpp_funcs_meta = function(Rmodobj) {
  funcs_cpp_head = if (Rmodobj[["option"]][["use.ad"]]) Cpp_resources[["funcs_ad_cpp_head"]] else Cpp_resources[["funcs_cpp_head"]]
  funcs_cpp_code = c(Rmodobj[["eval_cpp"]][["userfunc"]], Rmodobj[["eval_cpp"]][["ss_func"]], Rmodobj[["eval_cpp"]][["dyn_func"]])
  distr_head     = distr_cpp_head(funcs_cpp_code)
  int_head       = int_cpp_head(funcs_cpp_code)
  funcs_h_head   = c(Cpp_resources[["funcs_h_head_stat"]], if (Rmodobj[["model"]][["is_dynamic"]]) Cpp_resources[["funcs_h_head_dyn"]])

  return(list(
    funcs_cpp_head = funcs_cpp_head,
    funcs_cpp_code = funcs_cpp_code,
    funcs_h_head   = funcs_h_head,
    distr_head     = distr_head,
    int_head       = int_head,
    use_boost      = distr_head[["boost"]] || int_head[["boost"]]
  ))
}

# writes the core C++ source and header files into srcpath (shared by on-the-fly and package builds)
write_cpp_core_files = function(Rmodobj, srcpath, use_librmod, meta, on_the_fly = FALSE) {

  is_dynamic = Rmodobj[["model"]][["is_dynamic"]]
  initcpp    = Rmodobj[["eval_cpp"]][["initcpp"]]
  depends_bh = if (on_the_fly && meta[["use_boost"]]) Cpp_resources[["depends_bh"]] else NULL

  rm_backup_file = function(filename) {
    srcfile = file.path(srcpath, filename)
    if (!file.exists(srcfile)) return(invisible(NULL))
    backuppath = file.path(srcpath, "backup")
    if (!dir.exists(backuppath)) dir.create(backuppath)
    backupname = paste0(filename, "_backup_", format(Sys.time(), "%Y-%m-%d_%H-%M-%S"))
    file.copy(from = srcfile, to = file.path(backuppath, backupname), overwrite = TRUE)
    unlink(srcfile)
  }

  if (!use_librmod) {
    write2file(file.path(srcpath, "data.h"), initcpp[["data.h"]], cpp = TRUE)
    write2file(file.path(srcpath, "data.cpp"), initcpp[["data.cpp"]], cpp = TRUE)
    write2file(file.path(srcpath, "static.cpp"), Cpp_resources[["static_cpp"]], cpp = TRUE)
    write2file(file.path(srcpath, "support.cpp"), Cpp_resources[["support_cpp"]], cpp = TRUE)
    write2file(file.path(srcpath, "unpack.h"), initcpp[["unpack.h"]], cpp = TRUE)
    if (is_dynamic) {
      write2file(file.path(srcpath, "dynamic.cpp"), Cpp_resources[["dynamic_cpp"]], cpp = TRUE)
    } else if (!on_the_fly) {
      rm_backup_file("dynamic.cpp")
    }
  } else {
    write2file(file.path(srcpath, "data.h"), initcpp[["data_pimpl.h"]], cpp = TRUE)
    write2file(file.path(srcpath, "data.cpp"), initcpp[["data_pimpl.cpp"]], cpp = TRUE)
    write2file(file.path(srcpath, "unpack.h"), initcpp[["unpack_pimpl.h"]], cpp = TRUE)
    if (!on_the_fly) {
      rm_backup_file("dynamic.cpp")
      rm_backup_file("static.cpp")
      rm_backup_file("support.cpp")
    }
  }

  write2file(file.path(srcpath, "funcs.h"), meta[["funcs_h_head"]], cpp = TRUE)
  write2file(file.path(srcpath, "funcs.cpp"),
             c(meta[["funcs_cpp_head"]], meta[["distr_head"]][["head"]], meta[["int_head"]][["head"]], meta[["funcs_cpp_code"]]), cpp = TRUE)

  if (length(meta[["distr_head"]][["head"]]) > 0) {
    write2file(file.path(srcpath, "distributions.h"), Cpp_resources[["distributions_h"]], cpp = TRUE)
  } else if (!on_the_fly) {
    unlink(file.path(srcpath, "distributions.h"))
  }

  if (length(meta[["int_head"]][["head"]]) > 0) {
    write2file(file.path(srcpath, "integrate.h"), Cpp_resources[["integrate_h"]], cpp = TRUE)
  } else if (!on_the_fly) {
    unlink(file.path(srcpath, "integrate.h"))
  }

  write2file(file.path(srcpath, "support.h"), Cpp_resources[["support_h"]], cpp = TRUE)
  write2file(file.path(srcpath, "static.h"), Cpp_resources[["static_h"]], cpp = TRUE)
  write2file(file.path(srcpath, "interface_static.cpp"),
             c(Cpp_resources[["interface_static_cpp"]], if (on_the_fly && !is_dynamic) c(depends_bh, Cpp_resources[["on_the_fly_tail_static"]]) else NULL), cpp = TRUE)
  write2file(file.path(srcpath, "interface_static.h"), Cpp_resources[["interface_static_h"]], cpp = TRUE)
  file.copy(from = file.path(system.file("resources", package = "Rmod"), "RcppEigenInclude.h"), to = srcpath, overwrite = TRUE, copy.date = TRUE)

  if (is_dynamic) {
    write2file(file.path(srcpath, "interface_dynamic.cpp"),
               c(Cpp_resources[["interface_dynamic_cpp"]], if (on_the_fly) c(depends_bh, Cpp_resources[["on_the_fly_tail_dynamic"]]) else NULL), cpp = TRUE)
    write2file(file.path(srcpath, "interface_dynamic.h"), Cpp_resources[["interface_dynamic_h"]], cpp = TRUE)
    write2file(file.path(srcpath, "dynamic.h"), Cpp_resources[["dynamic_h"]], cpp = TRUE)
  } else if (!on_the_fly) {
    rm_backup_file("interface_dynamic.cpp")
    rm_backup_file("interface_dynamic.h")
    rm_backup_file("dynamic.h")
  }

  return(invisible(NULL))
}

# generates and compiles multiple on-the-fly cpp files using Rcpp::sourceCpp()
Rmodobj2cpp_onthefly = function(Rmodobj, standalone = FALSE, verbose, envir) {

  check_rcpp_deps("Compiling a model to C++")
  use_librmod = resolve_librmod(standalone, verbose = verbose)
  pch_flag    = if (!standalone) pchavailable(verbose = verbose) else ""

  text_cpp_compiling = paste0("{cli::symbol$arrow_right} Compiling C++ code", if (use_librmod) " using precompiled library", " ...")
  text_cpp_done      = paste0("Compiled C++ code", if (use_librmod) " using precompiled library", ".")
  text_cpp_failed    = paste0("Compiling C++ code", if (use_librmod) " using precompiled library", " failed.")
  if (verbose) cli::cli_progress_step(text_cpp_compiling, msg_done = text_cpp_done, msg_failed = text_cpp_failed)

  srcpath = tempdir()
  unlink(file.path(srcpath, "*"))

  pkg_cxxflags_save = Sys.getenv("PKG_CXXFLAGS")
  pkg_libs_save     = Sys.getenv("PKG_LIBS")

  save_wd = getwd()
  on.exit({
    Sys.setenv("PKG_CXXFLAGS" = pkg_cxxflags_save)
    Sys.setenv("PKG_LIBS" = pkg_libs_save)
    setwd(save_wd)
    unlink(file.path(srcpath, "*"))
    })
  setwd(srcpath)

  Sys.setenv("PKG_CXXFLAGS" = paste("$(SHLIB_OPENMP_CXXFLAGS)", getwflags(), pch_flag))
  if (!use_librmod) {
    Sys.setenv("PKG_LIBS" = "$(SHLIB_OPENMP_CXXFLAGS)")
  } else {
    Sys.setenv("PKG_LIBS" = paste0("$(SHLIB_OPENMP_CXXFLAGS)", " -L", shQuote(file.path(system.file("precomplib", package = "Rmod"))), " -lrmod"))
  }

  meta = prep_cpp_funcs_meta(Rmodobj)
  write_cpp_core_files(Rmodobj, srcpath, use_librmod, meta, on_the_fly = TRUE)

  if (Rmodobj$model$is_dynamic) {
    Rcpp::sourceCpp(file = "interface_dynamic.cpp", showOutput = if (Sys.getenv("RMOD_RCPP_SHOWOUTPUT") != "") TRUE else FALSE, verbose = FALSE, rebuild = TRUE, cleanupCacheDir = FALSE, env = envir) # triggers compilation of all required *.cpp files in srcpath
  } else {
    Rcpp::sourceCpp(file = "interface_static.cpp", showOutput = if (Sys.getenv("RMOD_RCPP_SHOWOUTPUT") != "") TRUE else FALSE, verbose = FALSE, rebuild = TRUE, cleanupCacheDir = FALSE, env = envir)  # triggers compilation of all required *.cpp files in srcpath
  }

  if (verbose) cli::cli_progress_done()
}

# write all relevant data from Rmod-object to R scripts
Rmodobj2files = function(Rmodobj, writepath, standalone = TRUE, backup = TRUE, cpp = FALSE, verbose = TRUE) {

  pkgname = strrepl(Rmodobj$file$modname, "(_|\\.)*", "") %+% "cpp"

  if (!cpp) {
    Rscriptpath = writepath
  } else {
    pkgpath     = file.path(writepath, pkgname)
    Rscriptpath = file.path(pkgpath, "R")

    dir.create(file.path(writepath), showWarnings = FALSE)
    dir.create(file.path(writepath, pkgname), showWarnings = FALSE)

    cli::cli_h1("Generating R/C++-package: " %+% pkgname %+% "\n")
    writeLines(Pkg_resources[["gitignore"]], file.path(pkgpath, ".gitignore"))
    writeLines(Pkg_resources[["Rproj"]], file.path(pkgpath, paste0(pkgname, ".Rproj")))
    if (verbose) cli::cli_alert_success("Writing {fmtlin(paste0(pkgname, \".Rproj\"))} and {fmtlin(\".gitignore\")}.")

  }

  if (!requireNamespace("digest", quietly = TRUE)) {cli::cli_alert_danger("Package 'digest' required for 'write = TRUE'."); stop0()}

  # init parameters and Rmodctrl
  if (cpp) {
    initout = c(Rmodobj$eval$init_cpp)
    importpkgs = c("@import geigen", "@import Matrix", "@import RcppEigen", "@importFrom Rcpp evalCpp", "@useDynLib " %+% pkgname)
    if (!standalone) {
      initout = sub("^(\\s*)unpacks\\(", "\\1Rmod::unpacks(", initout)
      importpkgs = c("@import Rmod", importpkgs)
    }
    initend = "\n" %+% paste0("#' " %+% importpkgs, collapse = "\n") %+% "\nNULL"
  } else {
    initout = c(Rmodobj$eval$initscript, "")
    initend = NULL
  }
  initout = c(initout, initend)
  if (!standalone) initout = sub("\\=\\s*zeros\\(", "= Rmod::zeros(", initout)

  initout = sub("[[INSERT_RMODCTRL]]", paste0(list2file(Rmodobj$Rmodctrl), collapse = "\n"), initout, fixed = TRUE) # Rmodctrl only available now

  write2file(file.path(Rscriptpath, "init.R"), initout, backup)

  # load func functions to memory
  funcout    = c(gen_dual_lift_Rmodobj(Rmodobj), gen_int_Rmodobj(Rmodobj))

  temp_env = new.env()
  assign(".use_interm_terms", Rmodobj$option$use_interm_terms, envir = temp_env)
  int_info = Rmodobj[["integrate"]]
  if (!is.null(int_info) && length(int_info[["targets"]]) > 0) {
    mod_dr = int_build_drule(int_info[["targets"]], int_info[["formals"]], int_info[["addparamargs"]], full = FALSE)
    assign(".Rmod_drule", mod_dr[["drule"]], envir = temp_env)
    for (s in c(int_info[["deriv_str"]], int_info[["wrapper_str"]])) eval(parse(text = s), envir = temp_env)
  }

  if (length(Rmodobj$func$str) > 0) {
    for (myfun in Rmodobj$func$str) {
      eval(parse(text = myfun), envir = temp_env)
      funcout = c(funcout, if (cpp) "#' @export" else NULL, func2str(trimws(getlhs(myfun)), envir = temp_env), "")
    }
  }

  funcout = c(funcout, "Rmodfunc = list()\n\n")

  for (ii in seq_along(Rmodobj[["eval"]][["calib_func"]])) {
    temp_func = Rmodobj[["eval"]][["calib_func"]][[ii]]
    temp_func[1] = "Rmodfunc$" %+% temp_func[1]
    funcout = c(funcout, temp_func, "")
  }

  funcs = NULL
  if (!cpp) funcs = c(funcs, "ss_func")
  if (Rmodobj$model$is_dynamic) funcs = c(funcs, "dyn_func")

  for (myfunc in funcs) {
    temp_func = Rmodobj[["eval"]][[myfunc]]
    temp_func[1] = "Rmodfunc$" %+% temp_func[1]
    funcout = c(funcout, temp_func, "")
  }

  write2file(file.path(Rscriptpath, "funcs.R"), funcout, backup)

  # calib parameters
  calibout = aligneq(c(Rmodobj$calib$value, "tend=" %+% Rmodobj$model$tend) |> sortN())
  if (length(Rmodobj$eval$init_calib) > 0) calibout = c(aligneq(Rmodobj$eval$init_calib), "", calibout) # initialization of calib-only parameters first
  write2file(file.path(writepath, "calib.R"), calibout, backup)

  # solver functions
  if (standalone) {

    solverout = NULL

    solverfunc   = c("calib", "ss", "fillafter", "print_iter", "findroot", "fprintvals", "onlyshowfirst", "mathdet", "mathrepl", "zeros", "blanks", "unpacks", "packs", "orderN")
    if (!cpp) solverfunc = c(solverfunc, ".ssR")

    if (Rmodobj$model$is_dynamic) {
      solverfunc = c(solverfunc, "dynsolve", "fprintinfo", "checkBK", "linsys", "extendpath", "stochsim", "shock_add", "shock_unknown", "shock_imp", "shock_stoch", "var_stoch", "hpfilter", "hpfilter0")
      if (!cpp) solverfunc = c(solverfunc, c(".dynsolveR", "dyncollect", "dyncheck", "func2str", ".extendpathR", ".stochsimR", "singlerun", "autocor"))
    }

    solverfunc = solverfunc |> sortN()

    exportfunc = c("calib", "dynsolve", "extendpath", "hpfilter", "hpfilter0", "shock_add", "shock_imp", "shock_stoch", "shock_unknown", "ss", "stochsim", "var_stoch")

    for (mysolverfunc in solverfunc) solverout = c(solverout, func2str(mysolverfunc, prefix = if (!cpp) "Rmodfunc$" else if (mysolverfunc %in% exportfunc) "#' @export\n" else ""), "")

    # add export of several function names to cluster (only necessary if not in namespace of a package)
    solverout = mathrepl(solverout, "cl = parallel::makeCluster(nworkers)", 'cl = parallel::makeCluster(nworkers); parallel::clusterExport(cl, c("unpacks", "shock_stoch", "shock_imp", ".ssR", ".dynsolveR", "dyncollect", "dyncheck", ".extendpathR", "singlerun", "autocor", "findroot", "mathdet", "mathrepl", "hpfilter", "hpfilter0"))')

    if (cpp) {
      solverout = mathrepl(solverout, "Rmodfunc$", "")
    } else {
      solverout = c("", solverout, "if (\"Rmodfunc\" %in% search()) detach(\"Rmodfunc\"); attach(Rmodfunc)")
    }

    write2file(file.path(Rscriptpath, "solver.R"), solverout, backup)
  } else {

    # remove solver.R if unedited / move to backup if edited
    if (file.exists(file.path(Rscriptpath, "solver.R"))) {

      oldfile    = readLines(file.path(Rscriptpath, "solver.R"))
      tempold    = paste0(mathrepl(nospaces(cleanRmod(oldfile)), "\n", ""), collapse = "\n")
      hashold    = strextr0(oldfile, "(?<=\\<hash\\:)[a-z0-9]+(?=>)")
      hashnow    = md5(tempold)

      editedbyhand = hashnow != hashold

      if (editedbyhand) {

        backuppath = file.path(Rscriptpath, "backup")
        if (!dir.exists(backuppath)) dir.create(backuppath)

        backupname = paste0("solver.R", "_backup_", format(Sys.time(), "%Y-%m-%d_%H-%M-%S"))
        file.copy(from = file.path(Rscriptpath, "solver.R"), to = file.path(backuppath, backupname), overwrite = TRUE)

      }
      file.remove(file.path(Rscriptpath, "solver.R"))
    }

  }

  # run script
  runout = NULL

  runout = c(runout, "setwd(\"" %+% writepath %+% "\")", "")
  runout = c(runout, "rm(list = ls(all.names = TRUE))", "")
  if (Rmodobj$model$is_dynamic) {
    if (!cpp) runout = c(runout, "library(Matrix)")
    runout = c(runout, "library(geigen)")
  }
  if (Rmodobj$option$use.ad) runout = c(runout, "library(dual)")
  if (!standalone) runout = c(runout, "library(Rmod)")
  if (cpp) runout = c(runout, "library(" %+% pkgname %+% ")")
  runout = c(runout, "")
  if (!cpp) runout = c(runout, "source(\"funcs.R\", local = T)")
  if (standalone && !cpp) runout = c(runout, "source(\"solver.R\", local = T)")
  if (!cpp) {
    runout = c(runout, "source(\"init.R\", local = T)")
  } else {
    runout = c(runout, "init()")
  }
  runout = c(runout, "source(\"calib.R\", local = T)")
  runout = c(runout, "")
  runout = c(runout, "######################################################################", "")

  runout = c(runout, "cat(\"Running model: " %+% Rmodobj$file$modname %+% "\\n\\n\")")

  runout = c(runout, Rmodobj$run$str)

  write2file(file.path(writepath, "run.R"), runout, backup)
  if (verbose) cli::cli_alert_success("Writing R scripts to {fmtlin(writepath)}.")
}

# write all relevant data from Rmod-object to cpp files
Rmodobj2Rcpppkg = function(Rmodobj, writepath, standalone = FALSE, backup = TRUE, noinstall = FALSE, verbose = TRUE) {

  check_rcpp_deps("Creating an Rcpp package")

  use_pch     = !standalone
  use_librmod = resolve_librmod(standalone, verbose = verbose)

  pkgname = strrepl(Rmodobj$file$modname, "(_|\\.)*", "") %+% "cpp"

  # write all R-files into the package structure
  Rmodobj2files(Rmodobj, writepath, standalone = standalone, backup = backup, cpp = TRUE, verbose = verbose)

  pkgpath = file.path(writepath, pkgname)
  srcpath = file.path(pkgpath, "src")
  manpath = file.path(pkgpath, "man")

  dir.create(file.path(srcpath), showWarnings = FALSE)
  dir.create(file.path(manpath), showWarnings = FALSE)

  if (verbose) cli::cli_alert_success("Creating package {fmtlin(\"man\")} and {fmtlin(\"src\")} directories.")

  meta = prep_cpp_funcs_meta(Rmodobj)

  imports = c("Rcpp", "RcppEigen (>= 0.3.4)", "geigen", "Matrix")
  if (!standalone) imports = c(imports, "Rmod")

  descr = Pkg_resources[["DESCRIPTION"]]
  descr[1, "Package"] = pkgname
  descr[1, "Date"]    = format(Sys.Date(), "%Y-%m-%d")
  descr[1, "Imports"] = paste0(imports, collapse = ", ")
  descr[1, "LinkingTo"] = paste0(c("Rcpp", "RcppEigen", if (meta[["use_boost"]]) "BH" else NULL), collapse = ", ")

  write.dcf(descr, file = file.path(pkgpath, "DESCRIPTION"), indent = 4)
  if (verbose) cli::cli_alert_success("Writing {fmtlin(\"DESCRIPTION\")}.")

  namespaceout = if (standalone) Pkg_resources[["NAMESPACE"]] else Pkg_resources[["NAMESPACE_RMOD"]]

  exportfunc = NULL

  if (standalone) {

    exportfunc = c(exportfunc, "calib", "ss")

    if (Rmodobj$model$is_dynamic) {
      exportfunc   = c(exportfunc, "dynsolve", "extendpath", "stochsim", "shock_add", "shock_unknown", "shock_imp", "shock_stoch", "var_stoch", "hpfilter", "hpfilter0")
      namespaceout = c(namespaceout, paste0("export(", exportfunc, ")"))
    }
  }

  # extracting man pages from Rmod package can fail, e.g. after devtools::load_all()
  tryCatch({
    rd_files = tools::Rd_db("Rmod")
    rd_names = exportfunc |> paste0(".Rd") |> intersect(names(rd_files))
    rd_files = rd_files[rd_names]
    rd_names = names(rd_files)

    for (i in seq_along(rd_names)) {
      writeLines(capture.output(print(rd_files[[i]])), file.path(manpath, rd_names[i]))
    }
    writeLines(Pkg_resources[["init.Rd"]], file.path(manpath, "init.Rd"))
    if (verbose) cli::cli_alert_success("Writing man files to {fmtlin(manpath)}.")
  }, error = function(e) {
    if (verbose) cli::cli_alert_info("Failed to extract man files from Rmod.")
  })

  if (length(Rmodobj$func$names) > 0) {
    namespaceout = c(namespaceout, paste0("export(", Rmodobj$func$names, ")"))
  }

  namespaceout = unlist(strsplit(namespaceout, "\n"))
  namespaceout = c(namespaceout, "useDynLib(" %+% pkgname %+% ")")

  # sort NAMESPACE like roxygen2 does
  namespaceout[3:length(namespaceout)] = sort(namespaceout[3:length(namespaceout)], method = "radix")

  writeLines(namespaceout, file.path(pkgpath, "NAMESPACE"))
  if (verbose) cli::cli_alert_success("Writing {fmtlin(\"NAMESPACE\")}.")

  makevars = Pkg_resources[["Makevars"]]

  if (use_pch) {
    makevars = "PCH_INCLUDE = " %+% pchavailable(verbose = verbose) %+% "\n" %+% makevars
  }

  if (use_librmod) {
    makevars = makevars %+% " -L" %+% shQuote(system.file("precomplib", package = "Rmod")) %+% " -lrmod" # add to last line which is PKG_LIBS
  }

  write2file(file.path(srcpath, "Makevars"), makevars, backup)
  write2file(file.path(srcpath, "Makevars.win"), makevars, backup)
  if (verbose) cli::cli_alert_success("Writing {fmtlin(\"Makevars\")} and {fmtlin(\"Makevars.win\")}.")

  # write all cpp/h files to /src
  write_cpp_core_files(Rmodobj, srcpath, use_librmod, meta, on_the_fly = FALSE)

  if (verbose) cli::cli_alert_success("Writing C++ code to {fmtlin(srcpath)}.")

  if (!noinstall) {
    cli::cli_h1("Installing R/C++-package: {pkgname}\n")
    Rcpp::compileAttributes(pkg = pkgpath)
    unlink(file.path(Sys.getenv("R_LIBS_USER"), "00LOCK-" %+% pkgname), recursive = TRUE)
    install_pkg(pkgpath)
    cli::cli_alert_success("Info: R/C++ package {pkgname} successfully installed.\n")
  } else {
    cli::cli_alert_info("Info: R/C++ package {pkgname} was created but not installed.\n")
  }

}

# writes a vector of strings to a file
write2file = function(filename, stringvec, backup = TRUE, cpp = FALSE) {

  strprep    = unlist(strsplit(stringvec, "\n"))
  strprep    = strprep[strprep != ""]

  temp       = paste0(nospaces(cleanRmod(strprep, cpp)), collapse = "\n")
  stringhash = md5(temp)

  fpath      = dirname(filename)

  if (!dir.exists(fpath)) dir.create(fpath)

  if (file.exists(filename)) {

    oldfile    = readLines(filename)
    strprep2   = unlist(strsplit(oldfile, "\n"))
    strprep2   = strprep2[strprep2 != ""]

    tempold    = paste0(nospaces(cleanRmod(strprep2, cpp)), collapse = "\n")
    hashold    = strextr0(oldfile, "(?<=\\<hash\\:)[a-z0-9]+(?=>)")
    hashnow    = md5(tempold)

    editedbyhand = hashnow != hashold[1]

    if (editedbyhand) {

      backuppath = file.path(fpath, "backup")
      if (!dir.exists(backuppath)) dir.create(backuppath)

      backupname = paste0(basename(filename), "_backup_", format(Sys.time(), "%Y-%m-%d_%H-%M-%S"))
      file.copy(from = filename, to = file.path(backuppath, backupname), overwrite = TRUE)

    }

  }

  comment  = "###"
  if (cpp) comment = "//"

  header    = comment %+% " Automatically generated by Rmod v" %+% packageVersion("Rmod")
  timestamp = comment %+% " Time stamp: " %+% Sys.time()
  hash      = comment %+% " <hash:" %+% stringhash %+% ">\n\n"

  stringvec = c(header, timestamp, hash, stringvec)

  writeLines(stringvec, filename)

}

Rmodnamespace = function(stringvec) {

  if (length(stringvec) == 0) return(stringvec)

  Rmod_funcs = c("calib", "dynsolve", "extendpath", "hpfilter", "hpfilter0", "partial", "ss", "stochsim", "shock_add", "shock_imp", "shock_stoch", "shock_unknown", "var_stoch")

  for (rfunc in Rmod_funcs) {
    stringvec = strrepl(stringvec, "\\b" %+% rfunc %+% "\\(", "Rmod::" %+% rfunc %+% "(")
  }

  return(stringvec)
}

# checks if a precompiled header compatible with the current C++ compiler exists
pchavailable = function(verbose = TRUE) {

  CXX = getMake("CXX")

  if (grepl("\\bg\\+\\+", CXX)) {
    PCH_EXT = ".gch"
  } else if (grepl("\\bclang\\+\\+", CXX)) {
    PCH_EXT = ".pch"
  } else {
    return("")
  }

  loc = system.file("precomplib", package = "Rmod")
  if (!file.exists(file.path(loc, paste0("RcppEigenInclude.h", PCH_EXT)))) {
    return("")
  }
  if (!precomp_is_current(file.path(loc, "pch_meta.rds"))) {
    if (verbose) cli::cli_alert_warning("Precompiled header is outdated and will be ignored [re-run 'precompile()' to update].")
    return("")
  }
  return(paste0("-include ", shQuote(file.path(loc, "RcppEigenInclude.h")), " -Winvalid-pch"))

}

# generates compiler-specific flags (optimized for g++ and clang++, no flags for others)
getwflags = function() {

  out   = ""
  CXX   = getMake("CXX")

  if (grepl("\\b(g|clang)\\+\\+", CXX)) {
    out = paste(out, "-Wall -Wno-ignored-attributes -Wno-unused-variable -Wno-unused-but-set-variable")
  }

  if (grepl("\\bg\\+\\+", CXX)) {
    out = paste(out, "-fno-var-tracking-assignments")
  }
  
  return(out)
}

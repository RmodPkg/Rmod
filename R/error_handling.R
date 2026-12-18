# ++++++++++++++++++++++++++++++ error handling ++++++++++++++++++++++++++++++ #
# put all functions related to Rmod error handling here

# only errors triggered by the user should be caught
# development-related errors (e.g. argument checks for internal calls) should be thrown using base functions (i.e. stop())

# 3 possible patterns:
# - Rmoderr(...); cli::cli_alert_danger("{n} error{?s} found in ... block."); stop0(...) # for error message with positions, error count and throwing Rmod-error
# - Rmoderr(...); stop0(...)                                                             # for error message with positions and throwing Rmod-error
# - stoperr(...)                                                                         # for simple error message and throwing Rmod-error

# Stop quietly and without stack traceback (relevant for RStudio)
# errortype... 1) "input": related to incompatible or non-existing Rmod file
#              2) "preproc": related to the pre-processor
#              3) "syntax":  related to R-parse errors, invalid names, ...
#              4) "grammar": related to wrong Rmod file structure (missing declarations, keywords, ...)
#              5) "logic":   related to model-misspecification
# errorclass.. complete pass-through
stop0 = function(errortype, errorclass) {

  if (!missing(errorclass)) {
    class_out = errorclass
  } else {
    class_out = c("Rmod_error", "error", "condition")
    if (!missing(errortype)) class_out = c(paste0(errortype, "_error"), class_out)
  }

  opt = options(show.error.messages = FALSE, error = NULL)
  on.exit(options(opt))
  stop(structure(simpleError("", call = sys.call()), class = class_out))
}

printerr = function(errortype, str_err) paste(fmterr(paste0("! Error[", errortype, "]:")), str_err)

stoperr = function(errortype, str_err) {
  cli::cli_text(printerr(errortype, str_err), .envir = parent.frame())
  stop0(errortype)
}

# Prints a formatted Rmod error
# str_code:     string of code that should be displayed
# str_err:      error message
# pos1:         marked position of error within str_code (1-based start)
# pos2:         marked position of error within str_code (1-based end)
# orig_info:    a list of (list of original code (typically Rmodobj$file$str) where to search for str_code, vector of filenames)
# show:         what to show: "str_code", "line", "line_until_error" (fall back is "line_until_error")
# errortype:    string of error type: "input", "preproc", "syntax", "grammar", "logic"
# hint:         a hint text displayed below the error
Rmoderr = function(str_code,
                   str_err,
                   pos1 = 1,
                   pos2 = nchar(str_code),
                   orig_info = list(list(), character(0)),
                   show = "line_until_error",
                   errortype,
                   hint = NULL) {

  stopifnot(errortype %in% c("input", "preproc", "syntax", "grammar", "logic"))

  cli::cli_text(printerr(errortype, str_err |> escape_glue()))

  re_str_code = reblanks(str_code)

  # search original code: first match with equal numeric values (over all files), fall back to first match
  myfindpos    = integer(0)
  originalname = if (length(orig_info[[2]]) > 0) orig_info[[2]][length(orig_info[[2]])] else NULL
  found        = NULL

  if (nchar(re_str_code) > 0L) {
    for (i in seq_along(orig_info[[2]])) {
      tmp_find = regexpr(re_str_code, orig_info[[1]][[i]], perl = TRUE)
      tmp_pos  = which(tmp_find > 0)
      tmp_same = vapply(tmp_pos, function(r) numsequal(str_code, orig_info[[1]][[i]][r], tmp_find, r), logical(1))
      if (any(tmp_same)) {
        found = list(file = i, find = tmp_find, row = tmp_pos[tmp_same][1])
        break
      }
      if (is.null(found) && length(tmp_pos) > 0) found = list(file = i, find = tmp_find, row = tmp_pos[1])
    }
  }

  if (!is.null(found)) {
    originalvec  = orig_info[[1]][[found[["file"]]]]
    originalname = orig_info[[2]][found[["file"]]]
    myfind       = found[["find"]]
    myfindpos    = found[["row"]]
  }

  # not found in originalvec -> display without line and column number
  if (length(myfindpos) == 0) {
    rownum       = NULL
    kk           = 2
    n_code       = max(1L, nchar(str_code))
    pos1         = max(1L, min(as.integer(pos1), n_code))
    pos2         = max(pos1, min(as.integer(pos2), n_code))

    err = c("", fmtcode(paste0(str_code)), paste0(strrep(" ", pos1 - 1), fmterr(paste0(strrep("^", pos2 - pos1 + 1), "   ", str_err))), "")
    err = paste0("  ", err)

    filecoord    = ""

    # found in originalvec
  } else {
    rownum       = myfindpos
    colnum1      = myfind[rownum]
    colnum2      = colnum1 + attr(myfind, "match.length")[rownum] - 1
    kk           = nchar(as.character(rownum)) + 2

    # map raw positions in str_code to non-whitespace positions, then adjust for numeric literals written differently (e.g. 2 vs. 2.0)
    pos1         = rawpos2nws(str_code, pos1, at_end = FALSE)
    pos2         = rawpos2nws(str_code, pos2, at_end = TRUE)
    if (pos2 < pos1) pos2 = pos1

    cap_len      = attr(myfind, "capture.length")
    cap_len      = if (is.null(cap_len)) integer(0) else unname(cap_len[rownum, ])
    pos1         = mapnumpos(str_code, cap_len, pos1)
    pos2         = mapnumpos(str_code, cap_len, pos2, at_end = TRUE)

    str_code_nws = substr(originalvec[rownum], colnum1, colnum2)
    pos_nws1     = getposwithblanks(str_code_nws, pos1)
    pos_nws2     = getposwithblanks(str_code_nws, pos2)

    pos1offset   = pos_nws1 - 1
    pos2offset   = pos_nws2 - nchar(str_code_nws) # or nchar

    if (show == "str_code") {
      str_codenew  = str_code_nws
    } else if (show == "line") {
      str_codenew  = originalvec[rownum]
      pos_nws1     = colnum1 + pos1offset
      pos_nws2     = colnum2 + pos2offset
    } else {
      str_codenew  = substr(originalvec[rownum], 1, colnum2)
      pos_nws1     = colnum1 + pos1offset
      pos_nws2     = colnum2 + pos2offset
    }

    err = c("",
            fmtcode(paste0(str_codenew)),
            paste0(strrep(" ", pos_nws1 - 1), fmterr(paste0(strrep("^", pos_nws2 - pos_nws1 + 1), "  ", str_err))),
            "")

    err = paste0(strrep(" ", kk), fmtlin("|   "), err)
    err[2] = paste0(fmtlin(paste0(" ", rownum, " ")), substr(err[2], kk + 1, nchar(err[2])))

    filecoord    = fmtlin(paste0(":", rownum, ":", colnum1 + pos1offset))

  }

  if (!is.null(originalname)) {
    filestr        = fmtlin(paste0(strrep(" ", kk - 1), "--> ", originalname))
  } else {
    filestr        = fmtlin(paste0(strrep(" ", kk - 1), "--> [input]"))
  }

  filestr = paste0(filestr, filecoord)

  writeLines(filestr)

  if (!is.null(hint)) {
    writeLines(c(err, fmthint(paste("! Hint:", hint)), ""))
  } else {
    writeLines(c(err, ""))
  }
}

# uses regular R-parser to check syntax and parse line breaks to correctly group expressions
# restarts the R-parser at heuristically determined point after an error to collect multiple errors
Rparsecheck = function(stringvec, orig_info, block) {

  tmpchk = Rparsecheck_(stringvec)

  parsed = attr(tmpchk, "parsed")
  errors = attr(tmpchk, "errors")

  if (tmpchk > 0) {

    for (myerr in errors) {

      # add useful hints here:
      hint = NULL
      if (myerr$msg == "unexpected end of input") hint = "There is probably a closing bracket missing."

      pos = nchar(myerr[["code"]])
      Rmoderr(str_code = myerr[["code"]], str_err = myerr[["msg"]], pos1 = pos, pos2 = pos, orig_info = orig_info, show = "str_code", errortype = "syntax", hint = hint)
    }

    cli::cli_alert_danger("{tmpchk} syntax error{?s} found in '{block}' block.")
    stop0("syntax")

  }

  return(parsed)
}

# parses the error object caught when parse() fails
parse_error = function(error, row_offset = 0, col_offset = 0) {

  msg = strsplit(error$message, "\n")[[1]]
  myregex = regexec("<text>:(\\d+):(\\d+):\\s(.*)$", msg[1])
  msg_parsed = regmatches(msg[1], myregex)[[1]][-1]

  row = as.integer(msg_parsed[1])
  col = as.integer(msg_parsed[2])
  msg_txt = msg_parsed[3]

  myregex2 = regexec("\\d+:\\s(.*)$", msg[2])
  code = regmatches(msg[2], myregex2)[[1]][-1]

  return(list(code = code, msg = msg_txt, row = row + row_offset, col = col + col_offset))
}

Rparsecheck_ = function(stringvec) {

  numerr     = 0
  parsed     = NULL
  errors     = list()

  if (is.null(stringvec)) {
    return(structure(numerr, parsed = parsed))
  }

  stringvec = unlist(strsplit(stringvec, "\n")) |> nocomments() |> trimws()
  nn = length(stringvec)

  if (nn == 0) {
    return(structure(numerr, parsed = parsed, errors = errors))
  }

  rowpos  = 1
  colpos  = 0
  ignore_unclosed = FALSE

  repeat {

    if (rowpos > nn) break

    if (nchar(stringvec[rowpos]) <= colpos) {
      colpos = 0
      rowpos = rowpos + 1
    }

    if (rowpos > nn) break

    tmp_string    = stringvec[rowpos]
    tmp_stringvec = substr(tmp_string, colpos, nchar(tmp_string))
    if (rowpos < nn) {
      tmp_stringvec = c(tmp_stringvec, stringvec[(rowpos + 1):nn])
    }

    # Return structured result from tryCatch
    res = tryCatch(
      {
        tmp_parsed = parse(text = tmp_stringvec, n = 1, keep.source = TRUE) # only parse one expression at a time (keep.source = TRUE ensures srcref is attached in tests)
        tmp_pos = as.integer(attributes(tmp_parsed)$wholeSrcref)[c(3, 4)]


        list(
          ok       = TRUE,
          parsed   = tmp_parsed,
          rowpos   = rowpos + tmp_pos[1] - 1,
          colpos   = if (tmp_pos[2] == 0) 0 else tmp_pos[2] + colpos + 1,
          ignore   = FALSE,
          error    = NULL
        )
      },
      error = function(e) {
        tmp_error = parse_error(e, rowpos - 1, colpos)

        if (tmp_error$msg == "unexpected end of input") {
          tmp_error$code = tmp_string
          tmp_error$col = nchar(tmp_string)
        }

        skip = ignore_unclosed &&
          ((tmp_error$msg == "unexpected ')'") || (nchar(tmp_error$code) < 3))

        list(
          ok       = FALSE,
          parsed   = NULL,
          rowpos   = tmp_error$row,
          colpos   = tmp_error$col + 1,
          ignore   = TRUE,
          error    = if (!skip) tmp_error else NULL
        )
      }
    )

    # Update state based on result
    if (res$ok) {
      parsed = c(parsed, res$parsed)
      rowpos = res$rowpos
      colpos = res$colpos
      ignore_unclosed = res$ignore
    } else {
      rowpos = res$rowpos
      colpos = res$colpos
      ignore_unclosed = res$ignore
      if (!is.null(res$error)) {
        numerr = numerr + 1
        errors[[numerr]] = res$error
      }
    }
  }
  structure(numerr, parsed = parsed, errors = errors)
}

validopscheck = function(parselist, orig_info, validops = allowed_ops("compare"), block) {

  numerr = 0

  if (length(parselist) == 0) return(numerr)

  for (tmp_parse in parselist) {

    tmp_str = deparse0(tmp_parse)
    tmp_ast = expr2ast(tmp_parse)

    # check that only validops are used
    inval = listinvalid(tmp_ast, validops = validops)

    if (length(inval) > 0) {

      for (i in seq_along(inval)) {
        numerr = numerr + 1

        mypos  = regexpr(inval[i][[1]], tmp_str, fixed = TRUE)
        mypos_end = mypos + attr(mypos, "match.length") - 1

        hint = NULL
        if (mypos_end != mypos) hint = "Valid names must only contain ASCII letters, numbers, or underscores."
        Rmoderr(tmp_str, "expression with an invalid character", pos1 = mypos, pos2 = mypos_end,
          orig_info = orig_info, show = "str_code", errortype = "syntax", hint = hint)

      }
    }
  }
  if (numerr > 0) {
    stoperr("syntax", "{numerr} syntax error{?s} found in '{block}' block.")
  }
}

dim_error = function(found_errs, orig_info, block = "model") {

  nn = nrow(found_errs)

  if (nn > 0) {
    for (i in seq_len(nn)) {
      Rmoderr(found_errs[i, "expr"], paste("undefined index", found_errs[i, "undef_index"]), found_errs[i, "start_char"], found_errs[i, "stop_char"],
        orig_info = orig_info, errortype = "logic")
    }
    stoperr("logic", "{nn} logic error{?s} found in '{block}' block.")
  }
}

# need the (vars/params)$attrib field and the model$dim fields
dim_check = function(myattribs, dim) {

  name  = myattribs[, "name"]
  index = myattribs[, "index"]
  dim   = dim[, "name"]

  found_errs = data.frame("expr" = character(0), "undef_index" = character(0), "start_char" = integer(0), "stop_char" = integer(0))

  for (i in seq_len(nrow(myattribs))) {
    tmp_name  = name[i]
    tmp_index = unlist(index[i])
    if ((length(tmp_index) == 1) && (tmp_index == "")) next
    for (j in seq_along(tmp_index)) {
      curr_index = getuwords(tmp_index[j])
      for (k in seq_along(curr_index)) {
        if (!(curr_index[k] %in% c(dim, "tend"))) {
          tmp_expr = tmp_name %+% tmp_index[j]
          tmp_regex = regexpr("\\b" %+% curr_index[k] %+% "\\b", tmp_index[j], perl = TRUE)
          start_char = tmp_regex + nchar(tmp_name)
          stop_char  = start_char + attr(tmp_regex, "match.length") - 1
          found_errs = rbind(found_errs, data.frame("expr" = tmp_expr, "undef_index" = curr_index[k], "start_char" = start_char, "stop_char" = stop_char))
        }
      }
    }
  }
  return(found_errs)
}

# generates the expected unrolled instance names (1:d1 x ... x 1:dk) for a single variable/parameter
expected_pelem_names = function(name, dims, pelems) {
  if ((pelems == 1) && identical(as.numeric(dims), 0)) return(name)
  if (any(dims < 1)) return(character(0))
  if (length(dims) == 1L) return(paste0(name, "[", seq_len(dims), "]"))
  grid = expand.grid(lapply(dims, seq_len))
  return(paste0(name, "[", do.call(paste, c(grid, sep = ", ")), "]"))
}

# checks that all declared dimensional instances of endogenous variables occur in the unrolled model
# and that no variable or parameter uses out-of-bounds indices after unrolling
dim_coverage_check = function(vars_pelems, vars_actual, params_pelems = NULL, params_actual = character(0)) {

  norm_inst = function(x) {
    if (length(x) == 0) return(character(0))
    x = strrepl(x, ",\\s*tt\\s*[\\+\\-]*\\s*[0-9]*\\]", "\\]")
    x = strrepl(x, "\\[tt\\s*[\\+\\-]*\\s*[0-9]*\\]", "")
    x = strrepl(x, ",\\s*tend\\s*\\]", "\\]")
    x = strrepl(x, "\\[tend\\]", "")
    x = strrepl(x, "\\s*,\\s*", ", ")
    x = strrepl(x, "\\[\\s*", "\\[")
    x = strrepl(x, "\\s*\\]", "\\]")
    return(unique(x))
  }

  empty_errs = function() {
    return(data.frame("kind" = character(0), "name" = character(0), "dims" = character(0), "issue" = character(0), "items" = I(list())))
  }

  check_table = function(pelems_df, actual_vec, kind, check_missing) {
    out = empty_errs()
    if (is.null(pelems_df) || nrow(pelems_df) == 0) return(out)

    actual_norm  = norm_inst(actual_vec)
    actual_split = if (length(actual_norm) > 0) split(actual_norm, strip_ind(actual_norm)) else list()

    for (i in seq_len(nrow(pelems_df))) {
      nm   = pelems_df[i, "name"]
      dims = as.numeric(unlist(pelems_df[i, "dims"]))
      pel  = pelems_df[i, "pelems"]

      expected = expected_pelem_names(nm, dims, pel)
      actual   = actual_split[[nm]]
      if (is.null(actual)) actual = character(0)

      dims_str  = if ((pel == 1) && identical(dims, 0)) "scalar" else paste0(dims, collapse = " x ")
      oob       = setdiff(actual, expected)
      missing_i = if (check_missing) setdiff(expected, actual) else character(0)

      if (length(oob) > 0) {
        out = rbind(out, data.frame("kind" = kind, "name" = nm, "dims" = dims_str, "issue" = "out_of_bounds", "items" = I(list(oob))))
      }
      if (length(missing_i) > 0) {
        out = rbind(out, data.frame("kind" = kind, "name" = nm, "dims" = dims_str, "issue" = "missing", "items" = I(list(missing_i))))
      }
    }
    return(out)
  }

  found_errs = rbind(
    check_table(vars_pelems, vars_actual, kind = "variable", check_missing = TRUE),
    check_table(params_pelems, params_actual, kind = "parameter", check_missing = FALSE)
  )

  return(found_errs)
}

dim_coverage_error = function(found_errs, block = "model", max_show = 10L) {

  nn = nrow(found_errs)
  if (nn == 0) return(invisible(NULL))

  for (i in seq_len(nn)) {
    kind     = found_errs[i, "kind"]
    kind_cap = paste0(toupper(substr(kind, 1L, 1L)), substr(kind, 2L, nchar(kind)))
    nm       = found_errs[i, "name"]
    dims_str = found_errs[i, "dims"]
    issue    = found_errs[i, "issue"]
    items    = found_errs[["items"]][[i]]
    n_items  = length(items)

    if (n_items > max_show) {
      shown_items = paste0(items[seq_len(max_show)], collapse = ", ")
      trunc_txt   = paste0(" ... (only first ", max_show, " shown)")
    } else {
      shown_items = paste0(items, collapse = ", ")
      trunc_txt   = ""
    }

    issue_txt = if (issue == "out_of_bounds") {
      if (n_items == 1L) "out-of-bounds index" else "out-of-bounds indices"
    } else {
      if (n_items == 1L) "missing instance" else "missing instances"
    }

    msg = paste0(kind_cap, " '", nm, "' (declared dims: ", dims_str, ") has ", n_items, " ", issue_txt, " in '", block, "': ", fmtlin(shown_items), trunc_txt)
    cli::cli_text(printerr("logic", escape_glue(msg)))
  }

  cli::cli_alert_danger("{nn} logic error{cli::qty(nn)}{?s} found in '{block}' block.")
  stop0("logic")
}

equalsignchk = function(stringvec, zero_allowed = FALSE, noparse = FALSE, orig_info, errortype = "grammar", line_cut_off = 60L, block) {

  numerr = 0

  for (jj in seq_along(stringvec)) {

    if (noparse) {
      temp_split  = strsplit(stringvec[jj], "(?<!=)=(?!=)", perl = TRUE) |> unlist()
      nn = length(temp_split) - 1
    } else {
      nn = count_equals(parse(text = stringvec[jj]) |> expr2ast())
    }

    if (!(zero_allowed && (nn == 0))) {
      if (nn != 1) {
        numerr = numerr + 1
        hint = "A statement requires exactly one '='."
        mm = nchar(stringvec[jj])

        if (mm > line_cut_off) {
          temp = substr(stringvec[jj], 0, line_cut_off)
        } else {
          temp = stringvec[jj]
        }
        Rmoderr(temp, if (nn > 1) "additional '=' found" else "missing '='", orig_info = orig_info, errortype = errortype, hint = hint)
      }
    }
  }

  if (numerr > 0) stoperr(errortype, "{numerr} {errortype} error{cli::qty(numerr)}{?s} found in '{block}' block.")

  return(stringvec)
}

# checks that there is no undefined function name and that no subsettable function call was used
funchk = function(stringvec, ignore, orig_info, block, errortype = "syntax") {

  if (is.null(stringvec)) return(stringvec)

  parsed = parse(text = stringvec)
  tmp    = extract_func_call_names(parsed, ignore)
  funs   = tmp[, "name"]
  calls  = tmp[, "call"]

  subset_funs = extract_subsettable_funcs(parsed)
  hint = "Is there an operator missing?"

  for (i in seq_along(funs)) {
    Rmoderr(calls[i], str_err = "undefined function name", pos2 = nchar(funs[i]), show = "line", orig_info = orig_info, errortype = errortype)
  }

  for (subset_fun in subset_funs) {
    Rmoderr(subset_fun, str_err = "subsettable functions not supported", show = "line", orig_info = orig_info, errortype = errortype, hint = hint)
  }

  if ({numerr = length(funs) + length(subset_funs)} > 0) { # nolint
    cli::cli_alert_danger("{numerr} {errortype} error{cli::qty(numerr)}{?s} found in '{block}' block.")
    stop0(errortype)
  }
}

# checks that time-indexed names (model variables and time-dependent parameters) are only referenced with 0 suffix (calibration value) in 'calib'
# (a missing 0 suffix silently introduces a new symbol and typically leads to an unbalanced calibration system)
calibvarchk = function(stringvec, varnames, ignore = character(0), orig_info, block = "calib", errortype = "logic") {

  if (length(stringvec) == 0) return(invisible(NULL))

  varnames = setdiff(varnames, ignore)
  numerr   = 0

  for (string in stringvec) {
    label_len = max(0, attr(regexpr("^\\s*[A-Za-z][A-Za-z0-9_]*(\\s*\\[[^]]*\\])?\\s*:(?!=)", string, perl = TRUE), "match.length"))
    body      = substring(string, label_len + 1)
    tmp_names = getnames(body)
    tmp_vars  = intersect(tmp_names[tmp_names[, "type"] == "symbol", "name"], varnames)

    for (tmp_var in tmp_vars) {
      pos1 = label_len + regexpr("\\b" %+% tmp_var %+% "\\b", body, perl = TRUE)
      Rmoderr(string,
              str_err   = "time-indexed name used without 0 suffix",
              pos1      = pos1,
              pos2      = pos1 + nchar(tmp_var) - 1,
              show      = "line",
              orig_info = orig_info,
              errortype = errortype,
              hint      = "Use '" %+% tmp_var %+% "0' to refer to the calibration value of '" %+% tmp_var %+% "' in '" %+% block %+% "'.")
      numerr = numerr + 1
    }
  }

  if (numerr > 0) {
    cli::cli_alert_danger("{numerr} {errortype} error{cli::qty(numerr)}{?s} found in '{block}' block.")
    stop0(errortype)
  }

  return(invisible(NULL))
}

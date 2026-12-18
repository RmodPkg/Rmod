# +++++++++++++++++++++++++++++ reduce functions +++++++++++++++++++++++++++++ #
# put everything related to reduce functions (sum_i, prod_i, mean_i, count_i) here

# Reduce functions are expanded at compile time into plain arithmetic, e.g.
#   sum_i(X[k, j, tt], k = 1:2)  ->  (X[1, j, tt] + X[2, j, tt])
# The expansion happens before loop controls are processed.
reduce_funcs = function() c("sum_i", "prod_i", "mean_i", "count_i")

reduce_pattern = function() "\\b(" %+% paste0(reduce_funcs(), collapse = "|") %+% ")\\s*\\("

# signals a user error within a reduce function call (caught and reported in expand_reduce())
# code... reduce function call as string, arg... argument to be marked (optional)
reduce_error = function(message, errortype, code, arg = NULL, hint = NULL) {
  cond = structure(class = c("reduce_error", "error", "condition"),
                   list(message = message, call = NULL, errortype = errortype, code = code, arg = arg, hint = hint))
  stop(cond)
}

# expands all reduce functions in a vector of strings (typically equations without loop controls)
expand_reduce = function(stringvec, dim, orig_info, block, verbose = TRUE) {

  if (length(stringvec) == 0) return(stringvec)

  numerr     = 0
  errortypes = character(0)
  infos      = character(0)

  for (i in which(strdet(stringvec, reduce_pattern()))) {

    res = tryCatch(expand_reduce_(stringvec[i], dim), reduce_error = function(e) e)

    if (inherits(res, "reduce_error")) {
      numerr     = numerr + 1
      errortypes = c(errortypes, res[["errortype"]])
      tmp_code   = res[["code"]]
      tmp_pos    = reduce_argpos(tmp_code, res[["arg"]])
      Rmoderr(tmp_code, res[["message"]], tmp_pos[1], tmp_pos[2], orig_info = orig_info, show = "line",
              errortype = res[["errortype"]], hint = res[["hint"]])
    } else {
      infos        = c(infos, attr(res, "info"))
      attributes(res) = NULL
      stringvec[i] = res
    }
  }

  if (numerr > 0) {
    stoperr(errortypes[1], "{numerr} error{?s} found in '{block}' block.")
  }

  if (verbose) for (info in unique(infos)) cli::cli_alert_info(info)

  return(stringvec)
}

# expands all reduce functions in a single string (outer calls first, nested calls recursively)
expand_reduce_ = function(string, dim) {

  infos = character(0)

  repeat {
    pos = regexpr(reduce_pattern(), string, perl = TRUE)
    if (pos < 0) break

    tmp_tail = substr(string, pos, nchar(string))
    tmp_rb   = findbracket(tmp_tail)[2]
    call_str = substr(tmp_tail, 1, tmp_rb)
    spec     = parse_reduce_call(call_str, dim)

    for (ind in spec[["unused"]]) {
      infos = c(infos, "Info: Index " %+% fmtlin(ind) %+% " does not occur in the body of " %+% fmtlin(escape_glue(call_str)) %+% ".")
    }

    grid = expand.grid(spec[["ranges"]], KEEP.OUT.ATTRS = FALSE)
    nn   = nrow(grid)

    if (spec[["fname"]] == "count_i") {
      repl = as.character(nn)
    } else {
      terms = character(nn)
      for (jj in seq_len(nn)) {
        tmp_term = spec[["body"]]
        for (kk in seq_along(spec[["names"]])) {
          tmp_term = strrepl(tmp_term, "\\b" %+% spec[["names"]][kk] %+% "\\b", as.character(grid[jj, kk]))
        }
        tmp_term  = evalbrackets(tmp_term) |> expand_reduce_(dim)
        infos     = c(infos, attr(tmp_term, "info"))
        terms[jj] = reduce_brack(tmp_term)
      }

      repl = switch(spec[["fname"]],
                    "sum_i"  = brack(paste0(terms, collapse = " + ")),
                    "prod_i" = brack(paste0(terms, collapse = " * ")),
                    "mean_i" = brack(brack(paste0(terms, collapse = " + ")) %+% " / " %+% nn))
    }

    string = substr(string, 1, pos - 1) %+% repl %+% substr(tmp_tail, tmp_rb + 1, nchar(tmp_tail))
  }

  attr(string, "info") = unique(infos)
  return(string)
}

# parses a single reduce function call (as string) into its function name, body, indices and ranges
parse_reduce_call = function(call_str, dim) {

  expr  = str2lang(call_str)
  fname = as.character(expr[[1]])
  args  = as.list(expr)[-1]

  arg_names = names(args)
  if (is.null(arg_names)) arg_names = rep("", length(args))

  has_body = (fname != "count_i")
  body     = NULL

  if (has_body) {
    if ((length(args) == 0) || (arg_names[1] != "")) {
      reduce_error("missing body (first argument) in '" %+% fname %+% "()'", "syntax", call_str)
    }
    body      = args[[1]]
    args      = args[-1]
    arg_names = arg_names[-1]
  }

  if (length(args) == 0) reduce_error("no index given in '" %+% fname %+% "()'", "syntax", call_str)

  dim_names = setdiff(dim[["name"]], "tt")
  ind_names = character(length(args))
  ranges    = vector("list", length(args))

  for (i in seq_along(args)) {

    if (arg_names[i] == "") {
      if (!is.name(args[[i]])) {
        hint = if (has_body) NULL else "'count_i()' takes only index arguments, e.g. 'count_i(j, k = 1:2)'."
        reduce_error("invalid index argument in '" %+% fname %+% "()'", "grammar", call_str, arg = deparse0(args[[i]]), hint = hint)
      }
      ind_names[i] = as.character(args[[i]])
      tmp_arg      = ind_names[i]
    } else {
      ind_names[i] = arg_names[i]
      tmp_arg      = ind_names[i] %+% "=" %+% deparse0(args[[i]])
    }

    ind = ind_names[i]

    if (ind %in% c("tt", "tend")) {
      reduce_error("the time index cannot be used in '" %+% fname %+% "()'", "grammar", call_str, arg = tmp_arg)
    }
    if (!strdet(ind, "^[a-z]+$")) {
      reduce_error("invalid index name '" %+% ind %+% "' in '" %+% fname %+% "()'", "grammar", call_str, arg = tmp_arg,
                   hint = "Index names must only consist of small letters.")
    }
    if (ind %in% ind_names[seq_len(i - 1)]) {
      reduce_error("duplicate index '" %+% ind %+% "' in '" %+% fname %+% "()'", "grammar", call_str, arg = tmp_arg)
    }

    if (arg_names[i] == "") {
      if (!(ind %in% dim_names)) {
        reduce_error("undefined index '" %+% ind %+% "' in '" %+% fname %+% "()'", "logic", call_str, arg = tmp_arg,
                     hint = "Either define the index in the 'dim' block or provide a range, e.g. '" %+% ind %+% " = 1:3'.")
      }
      ranges[[i]] = seq_len(dim[["value"]][dim[["name"]] == ind])
    } else {
      tmp_range = eval_reduce_range(args[[i]])
      if (is.null(tmp_range)) {
        reduce_error("invalid range for index '" %+% ind %+% "' in '" %+% fname %+% "()'", "syntax", call_str, arg = tmp_arg,
                     hint = "A range must be a non-empty vector of integers that can be evaluated at compile time, e.g. '" %+%
                       ind %+% " = 1:3' or '" %+% ind %+% " = c(1, 3)'.")
      }
      ranges[[i]] = tmp_range
    }
  }

  names(ranges) = ind_names

  body_str = NULL
  unused   = character(0)

  if (has_body) {
    body_str = deparse0(body)

    nested = reduce_nested_indices(body)
    if (length({tmp_coll = intersect(nested, ind_names)}) > 0) {
      reduce_error("nested reduce function re-uses index '" %+% tmp_coll[1] %+% "'", "grammar", call_str,
                   hint = "Nested reduce functions must use distinct indices.")
    }

    unused = ind_names[!vapply(ind_names, function(x) strdet(body_str, "\\b" %+% x %+% "\\b"), logical(1))]
  }

  return(list("fname" = fname, "body" = body_str, "names" = ind_names, "ranges" = ranges, "unused" = unused))
}

# evaluates a range expression of a reduce function, returns NULL if invalid
eval_reduce_range = function(expr) {

  if (length(all.vars(expr)) > 0) return(NULL)

  out = tryCatch(eval(expr, envir = baseenv()), error = function(e) NULL)

  if (!is.numeric(out) || (length(out) == 0) || any(!is.finite(out)) || any(out != round(out))) return(NULL)

  return(as.integer(out))
}

# collects all indices bound by reduce functions nested in an expression
reduce_nested_indices = function(expr) {

  out = character(0)

  recurse = function(e) {
    if (!is.call(e)) return(invisible(NULL))
    if (is.name(e[[1]]) && (as.character(e[[1]]) %in% reduce_funcs())) {
      tmp_args  = as.list(e)[-1]
      tmp_names = names(tmp_args)
      if (is.null(tmp_names)) tmp_names = rep("", length(tmp_args))
      skip = if (as.character(e[[1]]) == "count_i") 0 else 1
      for (i in setdiff(seq_along(tmp_args), seq_len(skip))) {
        if (tmp_names[i] != "") out <<- c(out, tmp_names[i]) else if (is.name(tmp_args[[i]])) out <<- c(out, as.character(tmp_args[[i]]))
      }
    }
    for (i in seq_along(e)[-1]) recurse(e[[i]])
  }

  recurse(expr)
  return(unique(out))
}

# puts a term into brackets unless it is a number, a (possibly indexed) name, or already enclosed in brackets
reduce_brack = function(string) {
  if (strdet(string, "^([0-9.]+|[A-Za-z][A-Za-z0-9_]*(\\[[^]]*\\])?)$")) return(string)
  if (identical(as.numeric(findbracket(string)), c(1, nchar(string)))) return(string)
  return(brack(string))
}

# position (1-based) of an argument within a reduce function call
reduce_argpos = function(code, arg) {

  if (is.null(arg)) return(c(1L, nchar(code)))

  pat  = "(?:,|\\()\\s*(" %+% reblanks(arg) %+% ")(?=\\s*(?:,|\\)))"
  hits = gregexpr(pat, code, perl = TRUE)[[1]]
  if (hits[1] < 0) return(c(1L, nchar(code)))

  cs = unname(attr(hits, "capture.start")[, 1])
  cl = unname(attr(hits, "capture.length")[, 1])
  k  = length(cs) # last match (index arguments follow body)
  return(c(cs[k], cs[k] + cl[k] - 1L))
}

# reduce functions are not allowed in the func block
reduce_check_func = function(stringvec, orig_info) {

  numerr = 0

  for (string in stringvec[strdet(stringvec, reduce_pattern())]) {
    pos      = regexpr(reduce_pattern(), string, perl = TRUE)
    tmp_tail = substr(string, pos, nchar(string))
    call_str = substr(tmp_tail, 1, findbracket(tmp_tail)[2])
    numerr   = numerr + 1
    Rmoderr(call_str, "reduce functions are not allowed in 'func' block", orig_info = orig_info, show = "line", errortype = "grammar")
  }

  if (numerr > 0) {
    stoperr("grammar", "{numerr} grammar error{?s} found in 'func' block.")
  }

  return(invisible(stringvec))
}

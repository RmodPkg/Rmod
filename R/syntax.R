# +++++++++++++++++++++++++++++ syntax functions +++++++++++++++++++++++++++++ #
# put all functions related to syntax checks and conversion here

Rmod_block_keywords = function() {
  return(c("model", "func", "calib", "preproc", "option", "dim", "startguess", Rmod_block_keywords_raw()))
}

Rmod_block_keywords_raw = function() {
  return(c("run", "prerun"))
}

allowed_funcs = function() {
  allowed_true = sapply(Rmod_allowed_funcs, isTRUE)
  funcs = sapply(Rmod_allowed_funcs, function(x) {
      a = attr(x, "cpp")
      if (is.null(a)) NA else a
    })
  funcs = funcs[allowed_true]
  return(structure(names(funcs), "cpp" = funcs))
}

# supported signatures of built-in functions in Rmod_allowed_funcs (excluding distribution functions in Rmod_distr_sigs)
Rmod_builtin_sigs = list(
  log       = function(x, base = exp(1)) NULL,
  log1p     = function(x) NULL,
  log10     = function(x) NULL,
  log2      = function(x) NULL,
  exp       = function(x) NULL,
  sqrt      = function(x) NULL,
  tan       = function(x) NULL,
  cos       = function(x) NULL,
  sin       = function(x) NULL,
  gamma     = function(x) NULL,
  is.finite = function(x) NULL
)

# builds dummy signature functions from a named list of formal argument name vectors (as returned by int_func_formals())
func_sigs = function(formals_list) {
  out = lapply(formals_list, function(nms) {
    frm = rep(list(quote(expr = )), length(nms))
    names(frm) = nms
    as.function(c(frm, list(NULL)), envir = emptyenv())
  })
  return(out)
}

# checks that calls to functions in 'sigs' only use valid arguments and supply all required arguments
func_argchk = function(stringvec, sigs, orig_info, block, errortype = "grammar") {

  if (length(stringvec) == 0 || length(sigs) == 0) return(invisible(NULL))

  calls  = extract_func_calls(parse(text = stringvec, keep.source = FALSE), names(sigs))
  numerr = 0

  for (cl in calls) {

    fname    = as.character(cl[[1]])
    sig      = sigs[[fname]]
    frm      = formals(sig)
    required = names(frm)[vapply(frm, function(x) identical(x, quote(expr = )), logical(1))]

    matched      = tryCatch(match.call(sig, cl), error = function(e) NULL)
    missing_args = if (is.null(matched)) character(0) else setdiff(required, names(matched)[-1])

    if (is.null(matched)) {
      str_err = "invalid argument in '" %+% fname %+% "()'"
    } else if (length(missing_args) > 0) {
      str_err = "missing argument '" %+% missing_args[1] %+% "' in '" %+% fname %+% "()'"
    } else {
      next
    }

    hint = if (length(frm) == 0) {
      "'" %+% fname %+% "()' takes no arguments."
    } else {
      "Expected arguments are: " %+% paste0(names(frm), collapse = ", ") %+% "."
    }

    numerr = numerr + 1
    Rmoderr(deparse0(cl), str_err = str_err, show = "line", orig_info = orig_info, errortype = errortype, hint = hint)
  }

  if (numerr > 0) {
    cli::cli_alert_danger("{numerr} {errortype} error{cli::qty(numerr)}{?s} found in '{block}' block.")
    stop0(errortype)
  }

  return(invisible(NULL))
}

# rewrites calls to functions in 'sigs' to positional arguments in canonical order,
# and rewrites two-argument log(x, base) to log(x) / log(base) (omitting base if base = exp(1))
func_normalize_expr = function(e, sigs) {

  if (is.expression(e)) return(as.expression(lapply(e, func_normalize_expr, sigs = sigs)))
  if (!is.call(e)) return(e)

  for (i in seq_along(e)[-1]) {
    if (is.call(e[[i]])) e[[i]] = func_normalize_expr(e[[i]], sigs)
  }

  if (!is.name(e[[1]])) return(e)
  fname = as.character(e[[1]])
  if (!(fname %in% names(sigs))) return(e)

  sig     = sigs[[fname]]
  matched = as.list(match.call(sig, e))[-1]
  frm     = formals(sig)

  if (fname == "log") {
    x_arg    = matched[["x"]]
    base_arg = matched[["base"]]
    if (is.null(base_arg) || identical(base_arg, quote(exp(1))) || identical(base_arg, call("exp", 1L))) {
      return(call("log", x_arg))
    }
    return(call("/", call("log", x_arg), call("log", base_arg)))
  }

  args = lapply(names(frm), function(nm) {
    if (!is.null(matched[[nm]])) return(matched[[nm]])
    if (identical(frm[[nm]], quote(expr = ))) stop("Missing argument '", nm, "' in ", deparse0(e), ".")
    return(frm[[nm]])
  })

  return(as.call(c(e[[1]], args)))
}

# applies func_normalize_expr() to a vector of expression strings
func_normalize = function(stringvec, sigs) {

  if (length(stringvec) == 0 || length(sigs) == 0) return(stringvec)

  out = character(length(stringvec))
  names(out) = names(stringvec)
  for (ii in seq_along(stringvec)) {
    expr = parse(text = stringvec[ii], keep.source = FALSE)[[1]]
    out[ii] = deparse_niceops(func_normalize_expr(expr, sigs))
  }

  return(out)
}

# extracts deparsed calls containing named arguments (excluding functions in 'ignore' and partial())
extract_named_arg_calls = function(stringvec, ignore = character(0)) {

  if (length(stringvec) == 0) return(character(0))

  results = character(0)

  recurse = function(e) {
    if (!is.call(e)) return(invisible(NULL))

    if (is.name(e[[1]]) && identical(as.character(e[[1]]), "partial")) return(invisible(NULL))

    if (is.name(e[[1]]) && !(as.character(e[[1]]) %in% ignore)) {
      nms = names(e)
      if (!is.null(nms) && any(nzchar(nms[-1]))) {
        results <<- c(results, deparse0(e))
      }
    }

    for (i in seq_along(e)[-1]) {
      if (is.call(e[[i]])) recurse(e[[i]])
    }
  }

  for (s in stringvec) {
    expr = parse(text = s, keep.source = FALSE)[[1]]
    recurse(expr)
  }

  return(unique(results))
}

allowed_ops   = function(set = "base") {
  arith   = c("+", "-", "*", "/", "^")
  base    = c("=", "(", "[")
  compare = c("==", "!=", "<=", ">=", "<", ">", "!")
  extend  = c(":=", ":", "|")
  comma   = c(":=", "if", "{")
  full    = c("%%", "%/%", "%in%",
              "<-", "->", "<<-", ":=",
              "[[", "{",
              ":", "::", ":::",
              "~", "!", "&", "|", "&&", "||",
              "$", "@",
              "if", "else", "for", "while", "repeat",
              "function", "return", "next", "break"
             )

  if (set == "arith")   return(arith)
  if (set == "base")    return(c(arith, base))
  if (set == "compare") return(c(arith, base, compare))
  if (set == "extend")  return(c(arith, base, compare, extend))
  if (set == "comma")   return(c(arith, base, compare, comma))
  if (set == "full")    return(c(arith, base, compare, full))

  stop("Illegal set argument!")
}

# create the ast (abstract syntax tree) of a quote() expression and store as a nested list
expr2ast  = function(y) {
  if (length(y) == 0) return(NULL)
  return(expr2ast_(y))
}

expr2ast_ = function(y) lapply(as.list(y), function(x) "if"(is.call(x), expr2ast_(x), x))

# listcheck gives bool if all nodes are valid mathematical expressions, numeric values, or function names (e.g., gives FALSE if a logical operator is found)
listcheck_ = function(mylist, validops) lapply(as.list(mylist), function(x) {
  "if"(length(x) == 1, validexpr(x, validops), listcheck_(x, validops))
  })

listcheck  = function(mylist, validops = allowed_ops("compare")) all(unlist(listcheck_(mylist, validops)))

# like listcheck but returns a vector of invalid expressions
listinvalid = function(mylist, validops) unique(unlist(mylist)[!unlist(listcheck_(mylist, validops))])

# replaces a pattern in a nested list (only matches the full information at any node)
listrepl = function(mylist, pattern, replacement) {
  lapply(mylist, function(x) "if"((length(x) == 1) && is.null(names(x)),
                                  "if"(x == pattern, "if"(is.character(replacement), as.symbol(replacement), replacement), x),
                                  listrepl(x, pattern, replacement)))
}

# removes elements based on pattern in a nested list
listrm  =  function(mylist, pattern) {
  if (length(mylist) == 0) return("")
  if (is.list(mylist)) {
    mylist = lapply(mylist, listrm, pattern = pattern)
    mylist = mylist[sapply(mylist, function(x) !identical(x, as.symbol(pattern)))]
  }
  return(mylist)
}

# puts if statements in brackets in a nested list and if AD == TRUE puts arguments .T()
listifbracket = function(mylist, AD = FALSE) lapply(mylist, function(x) "if"(length(x) > 1,
                                                    "if"(x[[1]] == "if",
                                                         {if (AD) {
                                                            x[[3]] = list(as.symbol(".T"), x[[3]])
                                                            if (length(x) == 4) x[[4]] = list(as.symbol(".T"), x[[4]])}
                                                         list(as.symbol("("), listifbracket(x, AD))},
                                                         listifbracket(x, AD)),
                                                    x))

# nice equation formatting (using R-parser)
niceeq = function(stringvec) {
  for (i in seq_along(stringvec)) stringvec[i] = str2lang(stringvec[i]) |> deparse_niceops() |> strrepl0("(?<!:):(?![:\\s=])", ": ")
  return(stringvec)
}

# wraps operators in single quotes (support for ast2expr)
operatorf = function(opin) {
  opin = as.character(opin)

  if (length(opin) > 1) stop("Unexpected multi-element operator in AST.")

  if (opin %in% allowed_ops("comma")) {
    return(paste0("'", opin, "'"))
  } else {
    return(opin)
  }
}

# converts an ast-list back into an R expression (as string)
# works only if AST was created using expr2ast(parse(text=...)) not if using expr2ast(quote(...))
ast2expr = function(x, named_args = TRUE) {
  out = str2lang(ast2expr_(x[[1]], named_args)) |> deparse_niceops() # need wrapper for deparse to correctly reassemble `:=`
  return(out)
}

# fixes the quirk that the R-parser does parse ':=' but does not support operator formatting for it
# does not support 'nested' operators
deparse_niceops = function(lang) {
  has_walrus = function(e) {
    if (!is.call(e)) return(FALSE)
    if (identical(e[[1]], as.name(":="))) return(TRUE)
    return(any(vapply(as.list(e), has_walrus, logical(1))))
  }
  if (!has_walrus(lang)) return(deparse0(lang))

  swap = function(e) {
    if (!is.call(e)) return(e)
    el = lapply(as.list(e), function(x) if (missing(x)) x else swap(x))
    if (identical(el[[1]], as.name(":="))) el[[1]] = as.name("<-")
    return(as.call(el))
  }
  out = deparse0(swap(lang))
  return(gsub(" <- ", " := ", out, fixed = TRUE))
}

ast2expr_ = function(x, named_args) {

  mystr = NULL
  x_names = names(x)

  if (!is.list(x)) return(deparse1(x))

  if (length(x) == 1) {
    mystr = paste0(mystr, x[[1]])
  } else {

    # Handle subsetted function calls (both [ and [[ operators)
    if (is.list(x[[1]]) && length(x[[1]]) == 3 && (as.character(x[[1]][[1]]) %in% c("[", "[["))) {
      func_name = ast2expr_(x[[1]][[2]], named_args)
      index_expr = ast2expr_(x[[1]][[3]], named_args)
      bracket_type = as.character(x[[1]][[1]])
      if (bracket_type == "[") {
        subsetted_func = paste0(func_name, "[", index_expr, "]")
      } else {
        subsetted_func = paste0(func_name, "[[", index_expr, "]]")
      }
      mystr = paste0(mystr, subsetted_func, "(")
      is_function_call = FALSE
    } else {
      mystr = paste0(mystr, operatorf(x[[1]]), "(")

      if (x[[1]] == "function") {
        x[[2]] = paste0(paste0(names(x[[2]]), collapse = ", "), ") ")
        x[[4]] = NULL
      }

      is_function_call = (x[[1]] == "function")
    }

    for (i in 2:length(x)) {
      x_names_fill = ""
      if (i < length(x)) ins = "," else ins = ")"
      if (is_function_call) ins = ""
      if (named_args && !is.null(x_names) && (x_names[i] != "")) x_names_fill = paste0(x_names[i], "=")
      if (length(x[[i]]) > 1) {
        mystr = paste0(mystr, x_names_fill, ast2expr_(x[[i]], named_args), ins)
      } else {
        mystr = paste0(mystr, x_names_fill, x[[i]], ins)
      }
    }
  }
  return(mystr)
}

shiftind_ = function(x) {

  ll = length(x)
  if (ll < 3) return(x)

  for (j in 3:ll) {
    if (is.numeric(x[[j]])) x[[j]] = x[[j]] - 1
  }

  return(x)
}

shiftind = function(ast) {
  lapply(ast, function(x) "if"(length(x) == 1,
                               x,
                               "if"(x[[1]] == "[",
                                    shiftind_(x),
                                    shiftind(x))))
}

# marks whole-number literals outside of index brackets, such that they are written as double literals in C++ (avoids integer division, e.g. 1/3)
# also marks Inf / -Inf for translation to std::numeric_limits<double>::infinity()
dblnum = function(ast) {
  lapply(ast, function(x) {
    if (is.list(x)) return(if (identical(x[[1]], as.symbol("["))) x else dblnum(x))
    if (is.numeric(x) && (length(x) == 1) && is.infinite(x)) return(as.symbol(if (x > 0) "Rmodinf__" else "Rmodninf__"))
    if (is.numeric(x) && (length(x) == 1) && strdet(as.character(x), "^[0-9]+$")) return(as.symbol("Rmoddbl__" %+% x))
    return(x)
  })
}

# gives boolean if valid expression
validexpr = function(ins, validops) {

  if (is.numeric(ins)) return(TRUE)
  ins = as.character(ins)

  if (ins %in% validops) return(TRUE)
  if (ins %in% names(Rmod_allowed_funcs)) return(TRUE)

  mystr = strextr0(ins, "[A-Za-z][A-Za-z0-9_]*")

  if (is.na(mystr)) return(FALSE)
  if (ins == mystr) return(TRUE) else return(FALSE)
}

# numeric literals (not part of a name) in code and a capturing regex that matches any numeric literal
# used by Rmoderr() as deparsing might change how numbers are written (e.g. 2.0 -> 2, 0.10 -> 0.1, 0.0001 -> 1e-04)
re_numlit = "(?<![A-Za-z0-9_.])[0-9]*\\.?[0-9]+(?:[eE][+-]?[0-9]+)?"
re_numany = "([0-9]*\\.?[0-9]+(?:[eE][+-]?[0-9]+)?\\.?)"

# returns a (perl) regex search string allowing arbitrary whitespace differences compared to input string
# numeric literals are replaced by capturing groups matching any numeric literal (see mapnumpos())
reblanks = function(string) {

  string = trimws(string)
  if (nchar(string) == 0L) return("")

  varnamechar = c(LETTERS, letters, "_", as.character(0:9))
  wordlike    = c(varnamechar, "\001")
  escapechar  = c("(", ")", "+", "*", "-", ".", "[", "]", "^", "$", "\\", "?", "|", "{", "}")

  string = gsub(re_numlit, "\001", string, perl = TRUE) # placeholder for numeric literals
  string = gsub("\\s+", " ", string)

  chars = strsplit(string, "")[[1]]
  nn    = length(chars)
  out   = character(nn)

  for (i in seq_len(nn)) {
    ch = chars[i]
    if (ch == " ") {
      out[i] = if ((chars[i - 1L] %in% wordlike) && (chars[i + 1L] %in% wordlike)) "\\s+" else "\\s*"
    } else {
      tok = if (ch %in% escapechar) paste0("\\", ch) else ch
      if (i < nn && chars[i + 1L] != " " && !((ch %in% varnamechar) && (chars[i + 1L] %in% varnamechar))) {
        tok = paste0(tok, "\\s*")
      }
      out[i] = tok
    }
  }

  temp = paste0(out, collapse = "")
  temp = gsub("\001", re_numany, temp, fixed = TRUE)

  return(temp)
}

# maps a position in string (ignoring blanks) to the position in the matched original code (ignoring blanks)
# numeric literals might be written differently in the original code (e.g. 2 vs. 2.0)
# cap_len: matched lengths of the numeric literals in the original code (capturing groups of reblanks())
# at_end:  if pos is within a numeric literal, map to its end (otherwise its start)
mapnumpos = function(string, cap_len, pos, at_end = FALSE) {

  tok = gregexpr(re_numlit, string, perl = TRUE)[[1]]
  if (tok[1] == -1 || length(cap_len) != length(tok)) return(pos)

  tok_len   = attr(tok, "match.length")
  tok_start = vapply(as.integer(tok), function(x) nchar0(substr(string, 1, x)), integer(1))
  tok_end   = tok_start + tok_len - 1

  shift  = sum((cap_len - tok_len)[tok_end < pos])
  inside = which(tok_start <= pos & pos <= tok_end)

  if (length(inside) == 1) {
    return(if (at_end) tok_start[inside] + shift + cap_len[inside] - 1 else tok_start[inside] + shift)
  }

  return(pos + shift)
}

# checks whether the numeric literals in string have the same values as the ones matched in the original code
# find: result of regexpr(reblanks(string), ..., perl = TRUE), row: element of the original code to check
numsequal = function(string, original, find, row) {

  nums = regmatches(string, gregexpr(re_numlit, string, perl = TRUE))[[1]]
  if (length(nums) == 0) return(TRUE)

  cap_start = attr(find, "capture.start")
  cap_len   = attr(find, "capture.length")
  if (is.null(cap_start) || ncol(cap_start) != length(nums)) return(FALSE)

  nums_orig = substring(original, cap_start[row, ], cap_start[row, ] + cap_len[row, ] - 1)

  x = suppressWarnings(as.numeric(nums))
  y = suppressWarnings(as.numeric(nums_orig))

  return(isTRUE(all(abs(x - y) <= 1e-12 * pmax(abs(x), abs(y))))) # tolerance as deparse() only keeps 15 significant digits
}

# converts a vector of algebraic R expressions (as strings) to C++ expressions (as strings)
R2Cpp_expr = function(stringvec, AD = FALSE) {

  if (length(stringvec) == 0) return(stringvec)

  for (i in seq_along(stringvec)) {
    stringvec[i] = R2Cpp_expr0(stringvec[i], AD)
  }

  return(stringvec)
}

# converts an algebraic R expression (as string) to a C++ expression (as string)
R2Cpp_expr0 = function(Rstr, AD = FALSE) {

  if (length(Rstr) != 1) stop("'R2Cpp_expr' requires a string input of length = 1.")

  if (strdet(Rstr, "^\\s*#")) return(mathrepl(Rstr, "#", "//"))

  # remove line breaks
  out = nolinebreaks(Rstr)

  # convert <<- to =
  out = mathrepl(out, "<<-", "=")

  # convert [..., tend] to [..., tend - 1]
  out = strrepl(out, "\\btend\\s*\\]", "tend - 1]")

  # convert tt outside of [...] to .t0 (and eventually to _t0)
  out = strrepl(out, "\\[[^]]*\\](*SKIP)(*F)|\\btt\\b", ".t0")

  # convert string to AST (with positional arguments for distribution and built-in functions)
  out = expr2ast(func_normalize_expr(distr_positional(parse(text = out)), Rmod_builtin_sigs))

  # put if clauses in brackets
  out = listifbracket(out, AD)

  # replace ^ with pow()
  out = listrepl(out, "^", "pow")

  # shift indices by -1 (if numeric, excludes tt)
  out = shiftind(out)

  # mark whole numbers outside of indices as doubles
  out = dblnum(out)

  # convert indexation brackets "[]" to "()"
  out = listrm(out, "[")

  # convert back to string
  out = ast2expr(out) |>
    strrepl("\\bRmoddbl__([0-9]+)\\b", "\\1.0") |>
    strrepl("\\bRmodinf__\\b", "std::numeric_limits<double>::infinity()") |>
    strrepl("\\bRmodninf__\\b", "(-std::numeric_limits<double>::infinity())")

  # convert if/else expression to ternary operator
  out = iftern(out)

  # rename different named functions (defined in Rmod_allowed_funcs), only function calls
  rename_terms = R2Cpp_names()
  out = Reduce(
        function(vec, i) strrepl(vec, "(?<![\\w.:])" %+% escape_regex(rename_terms$R[i]) %+% "\\s*\\(", rename_terms$cpp[i] %+% "("),
        seq_len(nrow(rename_terms)),
        init = out
      )

  # replace all '.' by '_'
  out = strrepl(out, "\\.(?![0-9])", "_")

  return(out)
}

# gives data frame of R and cpp function names
R2Cpp_names = function() {
  out = allowed_funcs()
  out = data.frame("R" = c(out, names(Rmod_cpp_only_funcs)), "cpp" = c(attr(out, "cpp"), unname(Rmod_cpp_only_funcs)))
  rownames(out) = NULL
  out = out[!is.na(out[, "cpp"]), ]
  return(out)
}

# converts if/else string expression to C++ ternary operator
iftern = function(string) {

  if_pos = gregexpr("\\bif\\s*\\(", string, perl = TRUE)[[1]]

  if_cond  = character(length(if_pos))
  if_brack = character(length(if_pos))

  if (if_pos[1] > 0) {
    for (i in seq_along(if_pos)) {
      tmp_str = substr(string, if_pos[i], nchar(string))
      if_cond[i]  = "if" %+% strrep(" ", attr(if_pos, "match.length")[i] - 3)
      if_brack[i] = brack(getbracket(tmp_str))
    }

    for (i in seq_along(if_pos)) {
      string = mathrepl(string, if_cond[i] %+% if_brack[i], if_brack[i] %+% " ?")
    }

    string = paste0("(", string, ")")
  }

  string = strrepl(string, "\\belse\\b", ":")

  return(string)
}

ifelse_match_count = function(string) {

  if_pos = gregexpr("\\bif\\b", string, perl = TRUE)[[1]]
  if_count = if (if_pos[1] == -1) 0 else length(if_pos)

  else_pos = gregexpr("\\belse\\b", string, perl = TRUE)[[1]]
  else_count = if (else_pos[1] == -1) 0 else length(else_pos)

  return(if_count == else_count)
}

iscodeline = function(stringvec) {
  out = !((stringvec == "{") | (stringvec == "}"))
  out[1] = FALSE
  return(out)
}

isterm = function(stringvec) strdet(stringvec, "<-")

insert_curly = function(stringvec) {

  nn = length(stringvec)
  if (stringvec[nn] != "}") {
    return(c(stringvec[1], "{", stringvec[2:nn], "}"))
  } else {
    return(stringvec)
  }
}

clause_in_one_line = function(stringvec) {

  xx = iscodeline(stringvec) & !(isterm(stringvec) | has_equals(stringvec))

  xx_min = min(which(xx))
  xx_max = max(which(xx))

  return(c(stringvec[1:(xx_min - 1)], paste(stringvec[xx_min:xx_max], collapse = " "), stringvec[(xx_max + 1):(length(stringvec))]))
}

funcR2cpp = function(f, addparams = NULL, func_addparams = NULL, ad.vars = NULL, AD = FALSE, envir = parent.frame()) {

  if (is.character(f)) { # string
    funcR2cpp_(f, deparse(get(f, envir = envir), width.cutoff = 500), addparams, func_addparams, ad.vars, AD)
  } else { # function
    funcR2cpp_(substitute(f), deparse(envir[[as.character(substitute(f))]], width.cutoff = 500), addparams, func_addparams, ad.vars, AD)
  }
}

funcR2cpp_ = function(fname, stringvec, addparams, func_addparams, ad.vars, AD) {

  stringvec = insert_curly(stringvec)
  stringvec = clause_in_one_line(stringvec)
  xx = iscodeline(stringvec)
  yy = isterm(stringvec) | has_equals(stringvec)
  code_interm = xx & yy
  code_return = xx & !yy
  for (ii in which(code_interm)) {
    stringvec[ii] = mathrepl(stringvec[ii], "<-", "=")
    stringvec[ii] = paste0("\t", R2Cpp_expr0(stringvec[ii], AD), ";")
  }
  for (ii in which(code_return)) {
    stringvec[ii] = paste0("\treturn ", R2Cpp_expr0(stringvec[ii], AD), ";")
  }
  argnames = cpp_func_args(stringvec[1])
  stringvec[1] = cpp_func_head(fname, stringvec[1], addparams, ad.vars, AD)
  stringvec = strrepl(stringvec, "\\b\\.e", "_x")
  stringvec = strrepl(stringvec, "\\b_e", "_x")
  stringvec = strrepl(stringvec, "\\.(?![0-9])", "_")

  func_names = names(func_addparams)

  func_decl = strdet(stringvec, "^\\s*(template|inline)")

  for (ii in seq_along(func_names)) {
    stringvec[!func_decl] = strrepl(stringvec[!func_decl], "\\b" %+% func_names[ii] %+% "\\(", func_names[ii] %+% "(" %+% mathrepl(func_addparams[ii], ",", ", "))
  }

  if (AD) return(funcR2cpp_body_ad(stringvec, strrepl(argnames, "\\.(?![0-9])", "_")))

  termsloc = which(strdet(stringvec, "^(\\s*|\t*)_x"))
  if (length(termsloc) > 0) {
    for (i in termsloc) {
      if (any(mstrdet(stringvec[i], paste0("\\b", ad.vars, "\\b")))) {
        typename = "_T"
        ad.vars = c(ad.vars, strextr(trimws(stringvec[i]), "^_x[0-9]+"))
      } else {
        typename = "double"
      }
      stringvec[i] = strrepl(stringvec[i], "^(\\s*|\t*)_x", paste0("\\1", typename, " _x"))
    }
  }
  return(stringvec)
}

# ad.vars... variables relevant for automatic differentiation (not used with AD = TRUE)
cpp_func_head =  function(fname, string, addparams = NULL, ad.vars = NULL, AD = FALSE) {
  if (AD) return(cpp_func_head_ad(fname, cpp_func_args(string), addparams))
  myvars = cpp_func_args(string)
  myargs = c(addparams, myvars)
  if (is.null(ad.vars)) {
    mytypes = c(rep("double", length(addparams)), rep("_T", length(myvars)))
  } else {
    mytypes = rep("double", length(myargs))
    mytypes[match(ad.vars, myargs)] = "_T"
  }
  return(paste0("inline _T ", fname, "(", paste0(paste(mytypes, myargs), collapse = ", "), ")"))
}

# names of the arguments of a deparsed R function head
cpp_func_args = function(string) {
  myvars = unlist(strextr(nospaces(string), "\\(.+\\)"))
  myvars = unlist(strsplit(substr(myvars, 2, nchar(myvars) - 1), ","))
  return(if (is.null(myvars)) character(0) else myvars)
}

# with automatic differentiation: the (explicit) arguments of user functions are template parameters, such that their types
# (double or _T) are determined at the call site (no AD overhead if called with double arguments, e.g. with parameters only)
# the return type is _T if any argument is _T, double otherwise (see Rmod::ad_t in Cpp_resources[["funcs_ad_cpp_head"]])
# (parameters are added as double arguments in front)
cpp_func_head_ad = function(fname, argnames, addparams = NULL) {
  params = if (length(addparams) > 0) paste("double", addparams) else character(0)
  if (length(argnames) == 0) return(paste0("inline double ", fname, "(", paste0(params, collapse = ", "), ")"))
  targs = "_targ_" %+% argnames
  head  = "template <" %+% paste0("typename ", targs, collapse = ", ") %+% ">"
  sig   = c(params, "const " %+% targs %+% "& _arg_" %+% argnames)
  return(head %+% "\ninline Rmod::ad_t<" %+% paste0(targs, collapse = ", ") %+% "> " %+% fname %+% "(" %+% paste0(sig, collapse = ", ") %+% ")")
}

# with automatic differentiation: body of a user function (see cpp_func_head_ad())
# - arguments keep the type of the call site (double or _T)
# - intermediate terms (_x) get the type of their expression
# - the return value and if/else branches (_T()) are converted to the return type _Tl by _Tc(), which avoids
#   AutoDiffScalars with derivatives of size 0 (see Rmod::ad_coherent)
funcR2cpp_body_ad = function(stringvec, argnames) {

  stringvec = strrepl(stringvec, "^(\\s*)(_x[0-9]+)\\s*=\\s*(.*);$", "\\1const auto \\2 = Rmod::ad_eval(\\3);")
  stringvec = strrepl(stringvec, "(?<![\\w:])_T\\(", "_Tc(")
  stringvec = strrepl(stringvec, "^(\\s*)return (.*);$", "\\1return _Tc(\\2);")

  rettype = if (length(argnames) > 0) "Rmod::ad_t<" %+% paste0("_targ_", argnames, collapse = ", ") %+% ">" else "double"
  args_ad = c(
    "\tusing _Tl = " %+% rettype %+% ";",
    if (length(argnames) > 0) "\tconst Rmod::ad_t<_targ_" %+% argnames %+% ">& " %+% argnames %+% " = _arg_" %+% argnames %+% ";" else NULL,
    "\tconst auto _Tc = [&](const auto& _v) { return Rmod::ad_coherent<_Tl>(" %+% paste0(c("_v", argnames), collapse = ", ") %+% "); };"
  )

  pos_curly = which(stringvec == "{")[1]
  return(c(stringvec[1:pos_curly], args_ad, stringvec[(pos_curly + 1):length(stringvec)]))
}

# maps a 1-based raw character position in string to a 1-based non-whitespace character position
# if pos lands on whitespace: at_end = FALSE snaps forward to next non-ws char, at_end = TRUE snaps backward to previous non-ws char
rawpos2nws = function(string, pos, at_end = FALSE) {
  chars  = strsplit(string, "")[[1]]
  is_nws = !grepl("\\s", chars)
  n_nws  = sum(is_nws)
  if (n_nws == 0L) return(1L)

  pos = max(1L, min(as.integer(pos), length(chars)))
  if (at_end) {
    nws = sum(is_nws[seq_len(pos)])
    return(max(1L, nws))
  } else {
    nws = sum(is_nws[seq_len(pos - 1L)]) + 1L
    return(min(n_nws, nws))
  }
}

# returns the position in a string including white spaces if given the position ignoring white spaces
getposwithblanks = function(string, pos) {
  sp_string = strsplit(string, "")[[1]]
  posvec    = seq_along(sp_string)
  posvec    = posvec[!grepl("\\s", sp_string)]
  return(posvec[pos])
}

# removes unnecessary branches from ifelse() in stringvec if if-conditions
#   can be evaluated using the constdf data frame
#   example: constdf = data.frame(name = c("a", "b"), value = c(1.5, 2.5)))
rmifbranch = function(stringvec, constdf = data.frame(character(0))) {

  if (length(stringvec) == 0) return(character(0))
  # if (nrow(constdf) == 0) return(stringvec) # would prevent trivial case of ifelse(T,...) from being evaluated

  # do not inherit from global environment
  local_env = new.env(parent = baseenv())

  for (i in seq_len(nrow(constdf))) {
    assign(constdf[i, 1], constdf[i, 2], envir = local_env)
  }

  for (i in seq_along(stringvec)) {
    stringvec[i] = parse(text = stringvec[i]) |> expr2ast() |> rmifbranch_(local_env) |> ast2expr()
  }

  return(stringvec)
}

# recursively find all "ifelse"
rmifbranch_ = function(mylist, envir) {
  lapply(mylist, function(x) "if"(is.list(x), "if"(x[[1]] == "if", evalbranch_(rmifbranch_(x, envir), envir), rmifbranch_(x, envir)), x))
}

# evaluates an if branch condition and removes one if branch if possible
evalbranch_ = function(x, envir) {

  cond = ast2expr(list(x[[2]]))
  check = evaluatable(parse(text = cond), envir)

  if (!check$evaluatable) return(x) # cannot be evaluated
  if (check$result) {
    return(x[[3]]) # 1st branch
  } else {
    return(x[[4]]) # 2nd branch
  }
}

# is an expression evaluatable in passed environment? returns (TRUE, result) or (FALSE, NULL)
evaluatable = function(expr, local_env) {

  ret = tryCatch({
    out = eval(expr, envir = local_env)
    list(evaluatable = TRUE, result = out)
  }, error = function(e) {
    list(evaluatable = FALSE, result = NULL)
  })

  if (!is.logical(ret$result)) ret = list(evaluatable = FALSE, result = NULL)

  return(ret)
}

# extracts function calls (for given function names) from an expression
extract_func_calls = function(expr, fns) {
  results = list()

  recurse = function(e) {
    if (is.call(e)) {
      if (is.name(e[[1]]) && as.character(e[[1]]) %in% fns) {
        results[[length(results) + 1L]] <<- e
      }
      for (i in seq_along(e)) recurse(e[[i]])
    }
  }

  if (is.expression(expr)) for (e in expr) recurse(e) else recurse(expr)
  return(results)
}

# extract all function names from calls
extract_func_call_names = function(expr, ignore = NULL) {

  ignore = c(allowed_ops("compare"), allowed_funcs(), ignore)

  results = data.frame(name = character(0), call = character(0))

  recurse = function(e) {
    if (is.call(e)) {
      if (is.name(e[[1]]) && !(as.character(e[[1]]) %in% ignore)) {
        results <<- rbind(results, data.frame(name = as.character(e[[1]]), call = ast2expr(list(e))))
      }
      for (i in seq_along(e)) recurse(e[[i]])
    }
  }

  if (is.expression(expr)) for (e in expr) recurse(e) else recurse(expr)
  return(results)
}

# extract all subsettable function calls (just func name or including arguments)
extract_subsettable_funcs = function(expr, name_only = FALSE) {
  results = character(0)

  recurse = function(e) {
    if (is.call(e)) {
      head = e[[1]]
      # Head is a [ call, e.g. f[1] — extract base name f
      if (is.call(head) && as.character(head[[1]]) == "[" && is.name(head[[2]])) {
        results <<- c(results, if (name_only) as.character(head[[2]]) else deparse(e))
      }
      for (i in seq_along(e)) recurse(e[[i]])
    }
  }

  if (is.expression(expr)) for (e in expr) recurse(e) else recurse(expr)
  return(results)
}

# get names from a stringvec
getnames = function(stringvec,
                    ignore = allowed_ops("full"),
                    include_index = FALSE) {
  return(parse(text = stringvec) |> expr2ast() |> getnames_from_ast(ignore = ignore, include_index = include_index))
}

# get names from an ast
getnames_from_ast = function(ast,
                     ignore = allowed_ops("full"),
                     include_index = FALSE) {

  node_to_name = function(node) {
    if (include_index) {
      ast2expr(list(node))
    } else {
      as.character(node[[2]])
    }
  }

  results = list()

  recurse = function(node) {
    if (is.list(node)) {
      head = node[[1]]
      if (is.name(head)) {
        head_chr = as.character(head)
        if (head_chr == "[") {
          results[[length(results) + 1L]] <<- list(name = node_to_name(node), type = "symbol")
        } else if (!(head_chr %in% ignore)) {
          results[[length(results) + 1L]] <<- list(name = head_chr, type = "call")
          if (length(node) > 1) for (i in 2:length(node)) recurse(node[[i]])
        } else {
          if (length(node) > 1) for (i in 2:length(node)) recurse(node[[i]])
        }
      }
    } else if (is.name(node)) {
      nm = as.character(node)
      if (!(nm %in% ignore) && nchar(nm) > 0) {
        results[[length(results) + 1L]] <<- list(name = nm, type = "symbol")
      }
    }
  }

  lapply(ast, recurse)
  out = unique(do.call(rbind.data.frame, results))
  if (length(out) == 0) out = data.frame(name = character(0), type = character(0))
  return(out)
}

# count the number of equal sign assignments in an AST
count_equals = function(ast) {
  count = 0

  recurse = function(x) {
    if (is.list(x)) {
      if (length(x) >= 3 && identical(x[[1]], as.symbol("="))) {
        count <<- count + 1
      }
      for (i in seq_along(x)) {
        recurse(x[[i]])
      }
    }
  }

  recurse(ast)
  return(count)
}

has_equals = function(stringvec) {
  sapply(parse(text = stringvec),
    function(x) count_equals(x |> expr2ast())) > 0
}

# finds common subexpressions (given by a string vector)
find_common_terms_str = function(str_list) {
  expr_list = lapply(str_list, str2lang)
  tmp = find_common_terms(expr_list)
  return(list(common_terms = lapply(tmp$common_terms, deparse1),
              modified_exprs = lapply(tmp$modified_exprs, deparse1))
  )
}

# finds common subexpressions in a list of R expressions
find_common_terms = function(expr_list) {
  to_str = function(e) paste(deparse1(e), collapse = " ")

  counts = new.env(hash = TRUE, parent = emptyenv())

  is_trivial_call = function(e) {
    is.call(e) && length(e) == 2 &&
      (identical(e[[1]], quote(`-`)) || identical(e[[1]], quote(`+`))) &&
      is.atomic(e[[2]])
  }

  traverse = function(e) {
    if (is.call(e)) {
      if (identical(e[[1]], quote(`(`))) {
        traverse(e[[2]])
        return(invisible(NULL))
      }
      if (is_trivial_call(e)) return(invisible(NULL))
      s = to_str(e)
      if (is.null(counts[[s]])) {
        counts[[s]] = list(count = 1, expr = e, str_len = nchar(s))
      } else {
        counts[[s]]$count = counts[[s]]$count + 1
      }
      for (i in seq_along(e)) {
        if (!identical(e[[i]], quote(expr=))) traverse(e[[i]])
      }
    }
  }

  lapply(expr_list, traverse)

  common = Filter(function(x) x$count > 1, as.list(counts))

  if (length(common) == 0) {
    return(list(common_terms = list(), modified_exprs = expr_list))
  }

  common = common[order(-sapply(common, `[[`, "str_len"))]

  replace_in_expr = function(e, target_str, replacement_name) {
    if (is.atomic(e) || is.name(e)) return(e)
    if (is.call(e)) {
      if (to_str(e) == target_str) return(as.name(replacement_name))
      for (i in seq_along(e)) {
        if (!identical(e[[i]], quote(expr=))) {
          e[[i]] = replace_in_expr(e[[i]], target_str, replacement_name)
        }
      }
      if (identical(e[[1]], quote(`(`)) && length(e) == 2 && is.name(e[[2]])) {
        return(e[[2]])
      }
    }
    return(e)
  }

  modified_exprs = expr_list
  common_terms_output = list()
  var_idx = 1

  for (s in names(common)) {
    var_name = paste0(".y", var_idx)
    target_str = to_str(common[[s]]$expr)

    common_terms_output = lapply(common_terms_output, replace_in_expr, target_str, var_name)
    common_terms_output[[var_name]] = common[[s]]$expr
    modified_exprs = lapply(modified_exprs, replace_in_expr, target_str, var_name)

    var_idx = var_idx + 1
  }

  common_terms_output = rev(common_terms_output)

  out = list(common_terms = common_terms_output,
             modified_exprs = modified_exprs)

  return(out)
}

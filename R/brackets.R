# ++++++++++++++++++++++++++++ bracket functions +++++++++++++++++++++++++++++ #
# put all functions related to brackets and equation rearranging here

# put bracket around a string
brack = function(string) return("(" %+% string %+% ")")

# remove index brackets
strip_index_brack = function(stringvec) {
  sapply(stringvec, strip_index_brack_)
}

strip_index_brack_ = function(string) {
  n = nchar(string)
  if ((n < 3) || substr(string, 1, 1) != "[" || substr(string, n, n) != "]") return(string)
  return(substr(string, 2, n - 1))
}

# finds opening and closing position of the first bracket
findbracket = function(string) {

  nn = nchar(string)
  lb = gregexpr("(", string, fixed = TRUE)[[1]][1]
  if (lb < 1) return(c(NA, NA))

  b_count = -1
  for (rb in (lb + 1):nn) {
    if (substr(string, rb, rb) == "(") b_count = b_count - 1
    if (substr(string, rb, rb) == ")") b_count = b_count + 1
    if (b_count == 0) break
  }

  return(c(lb, rb))

}

# get content of first bracket (vectorized function)
getbracket = function(string) {

  nn = length(string)
  out = NULL

  for (i in 1:nn) {
    lb_rb = findbracket(string[i])
    lb    = lb_rb[1]
    rb    = lb_rb[2]

    if (is.na(lb) || (lb + 1 == rb)) {
      out = c(out, "")
    } else {
      out = c(out, substr(string[i], lb + 1, rb - 1))
    }
  }
  return(out)
}

# evaluates indexes in brackets (such that one can do computations)
evalbrackets = function(stringvec) {

  if (is.null(stringvec)) return(NULL)

  pattern  = unique(unlist(strextr(stringvec, "\\[[a-z0-9_,\\+*/ -]*\\]")))
  repl     = unlist(lapply(pattern, evalbrackets_))
  dorepl   = which(pattern != repl)

  if (length(dorepl) > 0) {
    pattern = pattern[dorepl]
    repl    = repl[dorepl]
    for (i in seq_along(dorepl)) stringvec = mathrepl(stringvec, pattern[i], repl[i])
  }

  return(stringvec)
}

# evaluates a single index expression in a bracket (internal)
# here we assume that index expressions have been checked (name always left: i.e. "tt+1" not "1+tt")
evalbrackets_ = function(string) {

  nn = nchar(string)

  if (nn < 3) stop("No valid bracket expression passed!")

  # remove brackets
  string = substr(string, 2, nn - 1)
  stringvec = unlist(strsplit(string, ",", fixed = TRUE))

  for (i in seq_along(stringvec)) {
    temp_str = nospaces(stringvec[i])
    temp_ind = strextr0(temp_str, "\\b[a-z][a-z]*\\b")
    temp_num = strextr0(temp_str, "\\b[0-9][0-9]*\\b")

    # if index is empty, just a number, or just the character index go to next item
    if (temp_str == "" || temp_str %in% c(temp_ind, temp_num)) {
      stringvec[i] = temp_str
      next
    }

    if (is.na(temp_ind)) {
      temp_rest = temp_str
    } else {
      temp_rest = mathrepl(temp_str, temp_ind, "")
    }

    tryCatch(
      {
        temp_eval = eval(parse(text = temp_rest))
      },
      error = function(cond) {
        stop("Invalid square bracket term: " %+% temp_rest)
      }
    )

    if (is.na(temp_ind)) {
      stringvec[i] = as.character(temp_eval)
    } else {
      stringvec[i] = temp_ind %+% ind2char(temp_eval)
    }
  }

  return("[" %+% paste0(stringvec, collapse = ", ") %+% "]")
}

eq_bring2lhs_ = function(string, addzero = FALSE) {

  addzeroterm   = ""
  if (addzero) addzeroterm = " = 0"

  out = expr2ast(parse(text = string)) |> listrepl("=", "-") |> ast2expr()

  return(out %+% addzeroterm)
}

# a string vector as input, brings all additive terms to the left-hand side
eq_bring2lhs = function(stringvec, addzero = FALSE) {

  if ((length(stringvec) == 0) || any(is.na(stringvec))) return(NULL)

  out = NULL
  for (i in seq_along(stringvec)) {
    out = c(out, eq_bring2lhs_(stringvec[i], addzero))
  }
  return(out)
}

# get function arguments as string based on the keyword before
getfuncargs = function(string, keyword = "") {
  if (length(string) > 1) stop("String input must not be a vector!")
  if (length(string) == 0) return(NULL)
  if (!strdet(string, keyword)) return(NULL)
  return(unlist(strextr0(string, "(?<=" %+% keyword %+% "\\().*?(?=\\))") |> strsplit(",", fixed = TRUE)) |> nospaces())
}

# adds brackets to string expression if necessary for the string expression to be inserted in a mathematical expression
# (also evaluates numerical if possible)
exprbrack = function(string) {

  if (is_val(string)) {
    string = deparse0(eval(parse(text = string)))
  } else if (!grepl("^[A-Za-z][A-Za-z0-9_]*(\\[[^][]*\\])?$", string)) { # names and indexed names need no brackets
    string = paste0("(", string, ")")
  }

  return(string)
}

# append function arguments including the brackets from user function definition to function names
addfuncargbracket = function(stringvec) {

  if (length(stringvec) == 0) return(character(0))

  fnames   = getlhs(stringvec)
  tmp_rhs  = getrhs(stringvec)
  ftype    = unlist(strextr(tmp_rhs, "^[^\\(]*"))
  fargs    = getbracket(stringvec)
  firstarg = unlist(strextr(fargs, "^[^,]*"))

  out = rep("", length(stringvec))

  for (i in seq_along(stringvec)) {
    if (ftype[i] == "partial") {
      tmp = min(which(firstarg[i] == fnames))
      out[i] = fnames[i] %+% brack(fargs[tmp])
    } else {
      out[i] = fnames[i] %+% brack(fargs[i])
    }
  }

  return(out)
}

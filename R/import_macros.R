# ++++++++++++++++++++++++ Dynare macro processing ++++++++++++++++++++++++ #
# Written independently for Rmod, based only on the public Dynare macro-language documentation.
# Handles the common subset of Dynare macro directives for `importmod()`.
#
# The walker `macro_expand()` evaluates `@#define`, `@#if`, `@#for`, `@#include` and `@{...}`.
# Text inside the `model` block is collected as statements (split at ';'). In "Rmod" mode,
# statement-level loops inside the model block may be kept symbolic (iterator `i` -> `@i`)
# so that they can be written as `@FOR` loops. Each statement record therefore carries
#   inst: fully expanded text
#   sym:  text with symbolic iterators of folded loops
#   ctx:  list of enclosing folded loops (occ, key, vars, vals, idx)

stop_import = function(msg, class = "import_error") stop(structure(class = c(class, "error", "condition"), list(message = msg, call = NULL)))

new_macro_env = function() {
  base = new.env(parent = baseenv())
  base$mod    = function(a, b) a %% b
  base$strcat = function(...) paste0(...)
  base$ifelse = base::ifelse
  return(new.env(parent = base))
}

# translates a (Matlab-like) Dynare macro expression into R code
translate_macro_expr = function(expr) {

  chars = strsplit(expr, "")[[1]]
  n     = length(chars)
  parts = character(0)
  is_str = logical(0)
  stack = character(0)
  i = 1

  last_char = function() {
    code = paste0(parts, collapse = "")
    code = sub("\\s+$", "", code)
    if (nchar(code) == 0) "" else substr(code, nchar(code), nchar(code))
  }

  while (i <= n) {
    ch = chars[i]
    if (ch %in% c("'", "\"")) {
      j = i + 1
      while (j <= n && chars[j] != ch) j = j + 1
      if (j > n) stop_import("unterminated string in macro expression")
      str = paste0(chars[(i + 1):max(i + 1, j - 1)], collapse = "")
      if (j == i + 1) str = ""
      parts  = c(parts, deparse(str))
      is_str = c(is_str, TRUE)
      i = j + 1
      next
    }
    if (ch == "[") {
      if (strdet(last_char(), "[A-Za-z0-9_\\)\\]]")) {
        stack = c(stack, "idx"); parts = c(parts, "["); is_str = c(is_str, FALSE)
      } else {
        stack = c(stack, "vec"); parts = c(parts, "c("); is_str = c(is_str, FALSE)
      }
    } else if (ch == "]") {
      if (length(stack) == 0) stop_import("unbalanced brackets in macro expression")
      parts = c(parts, if (stack[length(stack)] == "idx") "]" else ")"); is_str = c(is_str, FALSE)
      stack = stack[-length(stack)]
    } else {
      parts = c(parts, ch); is_str = c(is_str, FALSE)
    }
    i = i + 1
  }

  # merge consecutive non-string chars, then replace words
  out = character(0)
  buf = ""
  for (k in seq_along(parts)) {
    if (is_str[k]) {
      out = c(out, translate_macro_words(buf), parts[k]); buf = ""
    } else {
      buf = paste0(buf, parts[k])
    }
  }
  out = c(out, translate_macro_words(buf))

  return(paste0(out, collapse = ""))
}

translate_macro_words = function(x) {
  x = gsub("\\btrue\\b", "TRUE", x, perl = TRUE)
  x = gsub("\\bfalse\\b", "FALSE", x, perl = TRUE)
  x = gsub("\\s+in\\s+", " %in% ", x, perl = TRUE)
  return(x)
}

# evaluates an expression; `folded` are names of symbolic iterators (which must not appear)
eval_macro_expr = function(expr, env, folded = character(0)) {

  code = tryCatch(translate_macro_expr(expr), error = function(e) stop_import(paste0("cannot translate macro expression '", expr, "': ", conditionMessage(e))))
  parsed = tryCatch(parse(text = code), error = function(e) stop_import(paste0("cannot parse macro expression '", expr, "'")))

  if (any(all.vars(parsed) %in% folded)) stop_import("symbolic iterator in expression", "import_symbolic")

  out = tryCatch(eval(parsed, envir = env),
                 error = function(e) stop_import(paste0("cannot evaluate macro expression '", expr, "': ", conditionMessage(e))))
  return(out)
}

macro_value_text = function(v) {
  if (is.logical(v)) return(paste0(ifelse(v, "1", "0"), collapse = ", "))
  if (is.numeric(v)) return(paste0(format(v, scientific = FALSE, trim = TRUE, digits = 15), collapse = ", "))
  return(paste0(as.character(v), collapse = ", "))
}

# substitutes @{expr}; returns inst and sym version of line
substitute_macro_vars = function(line, env, folded) {

  m = gregexpr("@\\{[^}]*\\}", line)[[1]]
  if (m[1] == -1) return(list(inst = line, sym = line))

  toks = regmatches(line, list(m))[[1]]
  inst_vals = character(length(toks))
  sym_vals  = character(length(toks))

  for (k in seq_along(toks)) {
    expr = trimws(substr(toks[k], 3, nchar(toks[k]) - 1))
    if (expr %in% folded) {
      inst_vals[k] = macro_value_text(get(expr, envir = env))
      sym_vals[k]  = "@" %+% expr
    } else {
      val = tryCatch(macro_value_text(eval_macro_expr(expr, env, folded)),
                     import_symbolic = function(e) stop(e),
                     import_error = function(e) NULL)
      if (is.null(val)) {
        inst_vals[k] = toks[k]; sym_vals[k] = toks[k]
      } else {
        inst_vals[k] = val; sym_vals[k] = val
      }
    }
  }

  inst = line; sym = line
  regmatches(inst, list(m)) = list(inst_vals)
  regmatches(sym, list(m))  = list(sym_vals)

  return(list(inst = inst, sym = sym))
}

warn_macro = function(st, msg) st$warn = unique(c(st$warn, msg))

push_macro_rec = function(st, rec) st$recs[[length(st$recs) + 1]] = rec

push_macro_stmt = function(st, inst, sym, ctx) {
  if (trimws(inst) == "") return(invisible(NULL))
  tidy = function(x) gsub("\\s+\\)", ")", trimws(x), perl = TRUE)
  push_macro_rec(st, list(kind = "stmt", inst = tidy(inst), sym = tidy(sym), blank = st$blank, ctx = ctx))
  st$blank = FALSE
}

# handles one non-macro line
handle_text_line = function(line, st, env, ctx) {

  folded = unlist(lapply(ctx, function(x) x[["vars"]]))
  res = substitute_macro_vars(line, env, folded)
  inst = res$inst
  sym  = res$sym

  if (!st$in_model) {
    push_macro_rec(st, list(kind = "raw", inst = inst))
    if (strdet(trimws(inst), "^model\\b[^;]*;\\s*$")) st$in_model = TRUE
    return(invisible(NULL))
  }

  if (strdet(trimws(inst), "^end\\s*;")) {
    push_macro_stmt(st, st$pend_i, st$pend_s, ctx)
    st$pend_i = ""; st$pend_s = ""; st$in_model = FALSE
    push_macro_rec(st, list(kind = "raw", inst = inst))
    return(invisible(NULL))
  }

  if (trimws(inst) == "" && trimws(st$pend_i) == "") {
    st$blank = TRUE
    return(invisible(NULL))
  }

  parts_i = strsplit(paste0(inst, " "), ";", fixed = TRUE)[[1]]
  parts_s = strsplit(paste0(sym, " "), ";", fixed = TRUE)[[1]]
  if (length(parts_i) != length(parts_s)) stop_import("inconsistent statement split")
  nseg = length(parts_i)

  for (k in seq_len(nseg - 1)) {
    push_macro_stmt(st, paste(st$pend_i, parts_i[k]), paste(st$pend_s, parts_s[k]), ctx)
    st$pend_i = ""; st$pend_s = ""
  }
  st$pend_i = trimws(paste(st$pend_i, parts_i[nseg]))
  st$pend_s = trimws(paste(st$pend_s, parts_s[nseg]))

  return(invisible(NULL))
}

find_macro_block_end = function(lines, i, open_re, close_re) {
  depth = 1
  j = i + 1
  while (j <= length(lines)) {
    tl = trimws(lines[j])
    if (strdet(tl, open_re)) {
      depth = depth + 1
    } else if (strdet(tl, close_re)) {
      depth = depth - 1
      if (depth == 0) return(j)
    }
    j = j + 1
  }
  stop_import("missing closing macro directive for '" %+% trimws(lines[i]) %+% "'", "import_fatal")
}

handle_macro_define = function(arg, st, env, ctx) {

  folded = unlist(lapply(ctx, function(x) x[["vars"]]))
  m = regmatches(arg, regexec("^([A-Za-z_][A-Za-z0-9_]*)\\s*(?:\\(([^)]*)\\))?\\s*(?:=\\s*(.*))?$", arg, perl = TRUE))[[1]]

  if (length(m) == 0) {
    warn_macro(st, "Malformed @#define directive: " %+% arg)
    return(invisible(NULL))
  }

  name = m[2]
  args = m[3]
  expr = sub(";\\s*$", "", trimws(m[4]))

  if (name %in% st$user) return(invisible(NULL))

  if (expr == "") expr = "true"

  if (nzchar(args)) {
    code = tryCatch(translate_macro_expr(expr), error = function(e) NULL)
    fn = if (is.null(code)) NULL else tryCatch(eval(parse(text = paste0("function(", args, ") ", code)), envir = env), error = function(e) NULL)
    if (is.null(fn)) {
      warn_macro(st, "Cannot translate macro function: " %+% arg)
    } else {
      assign(name, fn, envir = env)
    }
    return(invisible(NULL))
  }

  val = tryCatch(eval_macro_expr(expr, env, folded),
                 import_symbolic = function(e) stop(e),
                 import_error = function(e) {warn_macro(st, conditionMessage(e)); NULL})
  if (!is.null(val)) assign(name, val, envir = env)

  return(invisible(NULL))
}

eval_macro_condition = function(expr, st, env, ctx) {
  folded = unlist(lapply(ctx, function(x) x[["vars"]]))
  val = tryCatch(eval_macro_expr(expr, env, folded),
                 import_symbolic = function(e) stop(e),
                 import_error = function(e) {warn_macro(st, conditionMessage(e)); FALSE})
  return(length(val) > 0 && isTRUE(as.logical(val[1])))
}

snapshot_macro_state = function(st) list(recs = st$recs, pend_i = st$pend_i, pend_s = st$pend_s, blank = st$blank, in_model = st$in_model)

restore_macro_state = function(st, snap) {
  st$recs = snap$recs; st$pend_i = snap$pend_i; st$pend_s = snap$pend_s; st$blank = snap$blank; st$in_model = snap$in_model
}

can_fold_values = function(vals) {
  if (length(vals) == 0) return(FALSE)
  if (is.numeric(vals)) return(all(vals == round(vals)) && all(vals >= 1))
  return(all(strdet(as.character(vals), "^[A-Za-z0-9_]+$")))
}

walk_macro_lines = function(lines, st, env, ctx, src) {

  i = 1
  n = length(lines)

  while (i <= n) {

    line = lines[i]
    tl   = trimws(line)

    if (!strdet(tl, "^@#")) {
      handle_text_line(line, st, env, ctx)
      i = i + 1
      next
    }

    dir = sub("^@#([A-Za-z]+).*$", "\\1", tl)
    arg = trimws(sub("^@#[A-Za-z]+\\s*", "", tl))
    folded = unlist(lapply(ctx, function(x) x[["vars"]]))

    if (dir == "define") {

      handle_macro_define(arg, st, env, ctx)

    } else if (dir == "include") {

      path = tryCatch(eval_macro_expr(arg, env, folded), import_symbolic = function(e) stop(e), import_error = function(e) NULL)
      file = if (is.null(path)) NA else if (file.exists(path)) path else file.path(st$basedir, path)
      if (is.na(file) || !file.exists(file)) {
        warn_macro(st, "Cannot include file: " %+% arg)
        push_macro_rec(st, list(kind = "raw", inst = "#! <transl_error> " %+% tl))
      } else {
        inc = cleanmod(readLines(file), FALSE)
        walk_macro_lines(inc, st, env, ctx, file)
      }

    } else if (dir == "for") {

      j = find_macro_block_end(lines, i, "^@#for\\b", "^@#endfor\\b")
      body = if (j > i + 1) lines[(i + 1):(j - 1)] else character(0)
      key  = paste0(src, ":", i)

      content = sub("^for\\s+", "", sub("^@#", "", tl))
      sp = regexpr("\\s+in\\s+", content, perl = TRUE)
      lhs = if (sp > 0) trimws(substr(content, 1, sp - 1)) else ""
      rhs = if (sp > 0) trimws(substr(content, sp + attr(sp, "match.length"), nchar(content))) else ""
      vars = strsplit(gsub("[()]", "", lhs), ",")[[1]] |> trimws()
      rhs_parts = strsplit(rhs, "\\s+zip\\s+", perl = TRUE)[[1]] |> trimws()

      vals = NULL
      if (lhs != "" && rhs != "" && length(vars) == length(rhs_parts)) {
        vals = tryCatch(lapply(rhs_parts, function(x) eval_macro_expr(x, env, folded)),
                        import_symbolic = function(e) stop(e),
                        import_error = function(e) {warn_macro(st, conditionMessage(e)); NULL})
        if (!is.null(vals) && length(unique(lengths(vals))) != 1) {
          warn_macro(st, "Loop ranges of different length in: " %+% tl)
          vals = NULL
        }
      } else {
        warn_macro(st, "Malformed or unsupported @#for directive: " %+% tl)
      }

      if (is.null(vals)) {
        push_macro_rec(st, list(kind = "raw", inst = "#! <transl_error> " %+% tl))
      } else {
        nit = length(vals[[1]])

        can_fold = isTRUE(st$fold) && st$in_model && trimws(st$pend_i) == "" && !(key %in% st$unfold) &&
          length(vars) == 1 && grepl("^[a-z]+$", vars) && !(vars %in% folded) && nit > 0 && can_fold_values(vals[[1]])

        done = FALSE
        if (can_fold) {
          snap = snapshot_macro_state(st)
          st$occ = st$occ + 1
          occ = st$occ
          done = tryCatch({
            for (k in seq_len(nit)) {
              assign(vars, vals[[1]][k], envir = env)
              ctx2 = c(ctx, list(list(occ = occ, key = key, vars = vars, vals = vals[[1]], idx = k)))
              walk_macro_lines(body, st, env, ctx2, src)
              if (trimws(st$pend_i) != "") stop("incomplete statement in loop")
            }
            TRUE
          }, error = function(e) FALSE)
          if (!done) restore_macro_state(st, snap)
        }

        if (!done) {
          for (k in seq_len(nit)) {
            for (v in seq_along(vars)) assign(vars[v], vals[[v]][k], envir = env)
            walk_macro_lines(body, st, env, ctx, src)
          }
        }
      }

      i = j

    } else if (dir %in% c("if", "ifdef", "ifndef")) {

      j = find_macro_block_end(lines, i, "^@#(if|ifdef|ifndef)\\b", "^@#endif\\b")

      # branch boundaries at depth 1
      conds = list(list(dir = dir, arg = arg, from = i + 1))
      depth = 1
      if (j > i + 1) for (k in (i + 1):(j - 1)) {
        tk = trimws(lines[k])
        if (strdet(tk, "^@#(if|ifdef|ifndef)\\b")) depth = depth + 1
        else if (strdet(tk, "^@#endif\\b")) depth = depth - 1
        else if (depth == 1 && strdet(tk, "^@#(elseif|else)\\b")) {
          d2 = sub("^@#([A-Za-z]+).*$", "\\1", tk)
          conds[[length(conds)]]$to = k - 1
          conds[[length(conds) + 1]] = list(dir = d2, arg = trimws(sub("^@#[A-Za-z]+\\s*", "", tk)), from = k + 1)
        }
      }
      conds[[length(conds)]]$to = j - 1

      for (cd in conds) {
        ok = switch(cd$dir,
                    "if" = , "elseif" = eval_macro_condition(cd$arg, st, env, ctx),
                    "ifdef"  = exists(cd$arg, envir = env, inherits = FALSE),
                    "ifndef" = !exists(cd$arg, envir = env, inherits = FALSE),
                    "else"   = TRUE)
        if (ok) {
          if (cd$to >= cd$from) walk_macro_lines(lines[cd$from:cd$to], st, env, ctx, src)
          break
        }
      }

      i = j

    } else if (dir %in% c("endfor", "endif", "else", "elseif")) {

      warn_macro(st, "Orphaned macro directive: " %+% tl)
      push_macro_rec(st, list(kind = "raw", inst = "#! <transl_error> " %+% tl))

    } else {

      warn_macro(st, "Unhandled macro pre-processor directive: " %+% tl)
      push_macro_rec(st, list(kind = "raw", inst = "#! <transl_error> " %+% tl))

    }

    i = i + 1
  }

  return(invisible(NULL))
}

# main entry point
# lines: cleaned mod file lines, defines: named list of user defines, fold: allow symbolic loops (model block only)
# unfold: keys of loops that must not be folded
macro_expand = function(lines, defines = list(), fold = FALSE, unfold = character(0), basedir = ".", src = "mod") {

  env = new_macro_env()
  for (nm in names(defines)) assign(nm, defines[[nm]], envir = env)

  st = new.env()
  st$recs = list(); st$pend_i = ""; st$pend_s = ""; st$blank = FALSE; st$in_model = FALSE
  st$fold = fold; st$unfold = unfold; st$occ = 0; st$warn = character(0)
  st$user = names(defines); st$basedir = basedir

  walk_macro_lines(lines, st, env, list(), src)
  push_macro_stmt(st, st$pend_i, st$pend_s, list())

  text = unlist(lapply(st$recs, function(r) {
    if (r$kind == "raw") return(r$inst)
    return(c(if (isTRUE(r$blank)) "", paste0(r$inst, ";")))
  }))
  if (is.null(text)) text = character(0)

  return(list(recs = st$recs, text = text, warn = st$warn))
}

# ++++++++++++++++++++ model statement conversion helpers ++++++++++++++++++++ #

word_regex = "(?<![A-Za-z0-9_@.])[A-Za-z_][A-Za-z0-9_@]*"

extract_words = function(txt) {
  m = gregexpr(word_regex, txt, perl = TRUE)[[1]]
  if (m[1] == -1) return(character(0))
  return(regmatches(txt, list(m))[[1]])
}

# appends [tt], [tt+k], [tt-k] to flagged words; returns text and lag per word
tag_time_index = function(txt, flags) {

  m = gregexpr(word_regex, txt, perl = TRUE)[[1]]
  lag = rep(NA_integer_, length(flags))
  if (m[1] == -1) return(list(text = txt, lag = lag))

  starts = as.integer(m)
  lens   = attr(m, "match.length")
  out = ""
  pos = 1

  for (k in seq_along(starts)) {
    if (!isTRUE(flags[k])) next
    end = starts[k] + lens[k] - 1
    out = paste0(out, substr(txt, pos, end))
    rest = substr(txt, end + 1, nchar(txt))
    lm = regexec("^\\s*\\(\\s*([+-])\\s*(\\d+)\\s*\\)", rest, perl = TRUE)
    lmm = regmatches(rest, lm)[[1]]
    if (length(lmm) > 0) {
      sgn = lmm[2]; num = lmm[3]
      lag[k] = as.integer(paste0(sgn, num))
      out = paste0(out, "[tt", sgn, num, "]")
      pos = end + 1 + nchar(lmm[1])
    } else {
      lag[k] = 0L
      out = paste0(out, "[tt]")
      pos = end + 1
    }
  }

  out = paste0(out, substr(txt, pos, nchar(txt)))

  return(list(text = out, lag = lag))
}

instantiate_loop_vars = function(txt, ctx) {
  if (length(ctx) == 0) return(txt)
  nm  = vapply(ctx, function(x) x[["vars"]], character(1))
  val = vapply(ctx, function(x) as.character(x[["vals"]][x[["idx"]]]), character(1))
  ord = order(nchar(nm), decreasing = TRUE)
  for (k in ord) txt = mathrepl(txt, "@" %+% nm[k], val[k])
  return(txt)
}

# assigns one endogenous variable to each equation (a 'perfect' matching)
# cands: list of candidate variables per equation (ordered), rank0: preferred variable per equation (or NA)
match_equations_to_vars = function(cands, rank0) {

  n = length(cands)
  assigned = rep(NA_character_, n)

  for (i in seq_len(n)) {
    if (!is.na(rank0[i]) && !(rank0[i] %in% assigned)) assigned[i] = rank0[i]
  }

  claimed = unique(stats::na.omit(rank0))

  for (i in seq_len(n)) {
    if (!is.na(assigned[i])) next
    free = setdiff(cands[[i]], assigned)
    if (length(free) == 0) next
    pref = free[!(free %in% claimed)]
    assigned[i] = if (length(pref) > 0) pref[1] else free[1]
  }

  # augmenting paths for the remaining equations
  mm = new.env()
  mm$assigned = assigned

  augment = function(i, seen) {
    for (v in cands[[i]]) {
      if (v %in% seen$v) next
      seen$v = c(seen$v, v)
      j = which(mm$assigned == v)
      if (length(j) == 0 || augment(j[1], seen)) {
        mm$assigned[i] = v
        return(TRUE)
      }
    }
    return(FALSE)
  }

  for (i in which(is.na(assigned))) {
    seen = new.env(); seen$v = character(0)
    augment(i, seen)
  }

  return(mm$assigned)
}

fmt_for_values = function(vals) {
  if (is.numeric(vals)) {
    if (length(vals) > 1 && all(diff(vals) == 1)) return(paste0(vals[1], ":", vals[length(vals)]))
    return(paste0(vals, collapse = ", "))
  }
  return(paste0(vals, collapse = ", "))
}

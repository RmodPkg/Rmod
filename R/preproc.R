# +++++++++++++++++++++++++ pre-processor functions ++++++++++++++++++++++++++ #
# put functions related to pre-processing Rmod files here (except macrofuncs)

# evaluates @IF/@ELSE/@ELSEIF/@ENDIF in stringvec
preproc_if = function(stringvec, keyword, envir) {

  out         = NULL
  ifopen      = FALSE
  elseifopen  = FALSE
  elseopen    = FALSE
  include     = TRUE
  foundbranch = FALSE

  for (ii in seq_along(stringvec)) {

    out_temp = nospaces(stringvec[ii])

    if (strdet(out_temp, "^@IF\\(.*\\)$")) {

      if (ifopen) stoperr("preproc", "in '{keyword}' block: Cannot nest '@IF()'. Use '@ELSEIF()'.")
      if (elseifopen) stoperr("preproc", "in '{keyword}' block: Macro control flow has to start with '@IF()'.")
      if (elseopen) stoperr("preproc", "in '{keyword}' block: Macro control flow has to start with '@IF()'.")
      ifopen      = TRUE
      elseifopen  = FALSE
      elseopen    = FALSE

      foundbranch = FALSE
      cond = strextr(out_temp, "(?<=@IF\\().*(?=\\)$)") |> unlist()
      cond_temp = evaluatable(parse(text = cond), envir)
      if (!cond_temp$evaluatable) stoperr("preproc", "in '{keyword}' block: Condition in '@IF()' cannot be evaluated!")
      include = cond_temp$result
      if (include) foundbranch = TRUE

    } else if (strdet(out_temp, "^@ELSEIF\\(.*\\)$")) {

      if (!(ifopen || elseifopen)) stoperr("preproc", "in '{keyword}' block: '@ELSEIF()' has to follow '@IF()' or '@ELSEIF()'.")
      ifopen      = FALSE
      elseifopen  = TRUE
      elseopen    = FALSE

      if (!foundbranch) {
        cond = strextr(out_temp, "(?<=@ELSEIF\\().*(?=\\)$)") |> unlist()
        cond_temp = evaluatable(parse(text = cond), envir)
        if (!cond_temp$evaluatable) stoperr("preproc", "in '{keyword}' block: Condition in '@ELSEIF()' cannot be evaluated!")
        include = cond_temp$result
        if (include) foundbranch = TRUE
      } else {
        include = FALSE
      }

    } else if (strdet(out_temp, "^@ELSE$")) {

      if (!(ifopen || elseifopen)) stoperr("preproc", "in '{keyword}' block: '@ELSE' has to follow '@IF()' or '@ELSEIF()'.")
      if (elseopen) stoperr("preproc", "in '{keyword}' block: Multiple '@ELSE' statements.")
      ifopen      = FALSE
      elseifopen  = FALSE
      elseopen    = TRUE

      if (!foundbranch) {
        include = TRUE
        foundbranch = TRUE
      } else {
        include = FALSE
      }

    } else if (strdet(out_temp, "^@ENDIF$")) {

      if (!(ifopen || elseifopen || elseopen)) stoperr("preproc", "in '{keyword}' block: '@ENDIF' has to follow '@IF()', '@ELSEIF()', or '@ELSE'.")
      ifopen      = FALSE
      elseifopen  = FALSE
      elseopen    = FALSE

      include     = TRUE
      foundbranch = FALSE

    } else {
      if (include) out = c(out, stringvec[ii])
    }
  }

  if (ifopen || elseifopen || elseopen) stoperr("preproc", "in '{keyword}' block: Unclosed '@IF', '@ELSE', or '@ELSEIF' found. '@ENDIF' is missing.")

  return(out)
}

preproc_include = function(stringvec, path, orig_info) {

  has_includes = which(strdet(stringvec |> nocomments(), "@INCLUDE"))
  nn = length(has_includes)

  if (nn == 0) return(list(stringvec = stringvec, orig_info = orig_info))

  pattern = "^\\s*@INCLUDE\\s*\\(\\s*(['\"])(.+?)\\1\\s*\\)\\s*(?:#.*)?$"
  has_proper_includes   = which(strdet(stringvec, pattern))
  has_improper_includes = setdiff(has_includes, has_proper_includes)

  if (length(has_improper_includes) > 0) {
    for (tmp in stringvec[has_improper_includes]) {
      Rmoderr(tmp |> nocomments(), "Malformed @INCLUDE(...) statement.", orig_info = orig_info, show = "line", errortype = "preproc")
    }
    cli::cli_alert_danger("{length(has_improper_includes)} pre-processing error{?s} found."); stop0("preproc")
  }

  filenames = sub(pattern, "\\2", stringvec[has_proper_includes]) |> trimws()
  filenames = sapply(filenames, function(x) if (!is_absolute_path(x)) file.path(path, x) else x)

  for (tmp in filenames) {
    if (!strdet(tmp, "\\.Rmod$")) {
      Rmoderr(tmp, "One can only @INCLUDE() other Rmod files.", orig_info = orig_info, show = "line", errortype = "preproc")
      stop0("preproc")
    }
    if (!file.exists(tmp)) {
      Rmoderr(tmp, "File not found.", orig_info = orig_info, show = "line", errortype = "preproc")
      stop0("preproc")
    }
  }

  filecontents = lapply(filenames, function(x) readLines(x, warn = FALSE) |> cleanRmod0())

  for (i in rev(seq_along(has_proper_includes))) {
    stringvec = replace_at(stringvec, filecontents[[i]], has_proper_includes[i])
  }

  filenames    = c(orig_info[[2]], filenames)
  filecontents = c(orig_info[[1]], filecontents)
  orig_info    = list(filecontents, filenames)

  return(list(stringvec = stringvec, orig_info = orig_info))
}

# resolves syntactic sugar, e.g. | @x = A, B | @y = 1, 2 into @FOR (@x = A, B | @y = 1, 2) ... @ENDFOR
preproc_sugar = function(stringvec) {

  if (length(stringvec) == 0) return(stringvec)

  stringvec_nocomments = stringvec |> nocomments()

  where_at       = which(strdet(stringvec_nocomments, "\\|\\s*@[a-z]+"))
  where_for      = which(strdet(stringvec_nocomments, "^\\s*@FOR\\("))
  where_at       = setdiff(where_at, where_for)
  where_decl     = strdet(stringvec_nocomments, "^(?:[^=]*:|.*slack\\s*=.*:)") # a colon with no equal sign before (unless "slack\\s*)

  for (i in where_at) {
    line = stringvec[i]
    line_no_comment = stringvec_nocomments[i]

    parts = strsplit(line_no_comment, "\\|", fixed = FALSE)[[1]]

    if (length(parts) < 2) next  # No pipes, skip

    prev_decl = which(where_decl[1:i])
    if (length(prev_decl) == 0) next  # No declaration line found, skip

    main_part = parts[1] |> trimws()
    other_parts = parts[-1]

    # Identify macro controls: segments starting with @[a-z]+ =
    is_macro = grepl("^\\s*@[a-z]+\\s*=", other_parts)

    macro_controls = other_parts[is_macro] |> trimws()
    non_macro_parts = other_parts[!is_macro] |> trimws()

    if (length(macro_controls) == 0) next  # No macro controls, skip

    new_line = main_part
    if (length(non_macro_parts) > 0 && !all(non_macro_parts == "")) {
      non_macro_parts = non_macro_parts[non_macro_parts != ""]
      if (length(non_macro_parts) > 0) {
        new_line = new_line %+% " | " %+% paste(non_macro_parts, collapse = " | ")
      }
    }

    if (strdet(line, "#")) {
      comment_part = sub("^[^#]*", "", line)
      new_line = new_line %+% " " %+% comment_part
    }

    stringvec[i] = new_line %+% "\n@ENDFOR"

    loopctrl = paste(macro_controls, collapse = " | ")

    stringvec[max(prev_decl)] = "@FOR(" %+% loopctrl %+% ")\n" %+% stringvec[max(prev_decl)]
  }

  stringvec = stringvec |> strsplit("\\n") |> lapply(function(x) if (length(x) == 0) "" else x) |> unlist()

  return(stringvec)
}

# Helper function to expand integer range syntax (e.g., "1:3" -> c("1", "2", "3"))
expand_range_syntax = function(repl_string, keyword) {

  items = strsplit(repl_string, ",")[[1]] |> trimws()

  expanded_items = character(0)

  for (item in items) {
    if (grepl("^\\s*\\d+\\s*:\\s*\\d+\\s*$", item)) {

      parts = strsplit(item, ":")[[1]] |> trimws()
      start = as.integer(parts[1])
      end = as.integer(parts[2])

      if (is.na(start) || is.na(end)) {
        stoperr("preproc", "in '{keyword}' block: invalid range '{item}' in '@FOR()'. Range must contain valid integers.")
      }

      if (start < 1 || end < 1) {
        stoperr("preproc", "in '{keyword}' block: invalid range '{item}' in '@FOR()'. Only positive integers are allowed (start and end must be >= 1).")
      }

      if (start <= end) {
        seq_vals = seq(start, end, by = 1)
      } else {
        seq_vals = seq(start, end, by = -1)
      }

      expanded_items = c(expanded_items, as.character(seq_vals))

    } else if (grepl(":", item)) {
      stoperr("preproc", "in '{keyword}' block: invalid range syntax '{item}' in '@FOR()'. Range must be of the form 'start:end' where start and end are positive integers. Example: '@FOR(@i = 1:5)'")

    } else {
      expanded_items = c(expanded_items, item)
    }
  }

  return(expanded_items)
}

# evaluates @FOR/@ENDFOR in stringvec
preproc_for = function(stringvec, keyword) {

  MAX_CHAIN_VARS = 10

  out = NULL
  loop_stack = list()  # stack of active loops, each element: list(patterns, repls, body)

  for (ii in seq_along(stringvec)) {

    out_temp = nospaces(stringvec[ii]) |> nocomments()

    if (strdet(out_temp, "^@FOR\\(.*\\)$")) {

      arg = substr(out_temp, 6, nchar(out_temp) - 1)
      loop_segments = strsplit(arg, "\\|")[[1]] |> trimws()

      if (length(loop_segments) > MAX_CHAIN_VARS) {
        stoperr("preproc", "in '{keyword}' block: '@FOR()' supports a maximum of {MAX_CHAIN_VARS} chained loop variables, but {length(loop_segments)} were provided.")
      }

      patterns = character(length(loop_segments))
      repls = vector("list", length(loop_segments))

      for (seg_idx in seq_along(loop_segments)) {
        segment = loop_segments[seg_idx]

        pattern_temp = getlhs(segment)
        repl_temp = getrhs(segment)

        if (!strdet(pattern_temp, "^@[a-z]+$")) {
          stoperr("preproc", "in '{keyword}' block: pattern in '@FOR()' has to be REGEX '^@[a-z]+$'. Example: '@FOR(@s = a, b)'")
        }

        repl_items = expand_range_syntax(repl_temp, keyword)

        if (length(repl_items) < 1) {
          stoperr("preproc", "in '{keyword}' block: no valid replacement list given in '@FOR()'. Example: '@FOR(@s = a, b)'.")
        }

        patterns[seg_idx] = pattern_temp
        repls[[seg_idx]] = repl_items
      }

      if (length(patterns) != length(unique(patterns))) {
        stoperr("preproc", "in '{keyword}' block: duplicate pattern names in '@FOR()'. Each pattern must be unique.")
      }

      if (length(loop_stack) > 0) {
        outer_patterns = character(0)
        for (loop in loop_stack) {
          outer_patterns = c(outer_patterns, loop[["patterns"]])
        }
        collisions = intersect(patterns, outer_patterns)
        if (length(collisions) > 0) {
          stoperr("preproc", "in '{keyword}' block: pattern name '{collisions[1]}' in nested '@FOR()' conflicts with outer loop. Use different pattern names for nested loops.")
        }
      }

      new_loop = list(
        patterns = patterns,
        repls = repls,
        body = character(0)
      )
      loop_stack[[length(loop_stack) + 1]] = new_loop

    } else if (strdet(out_temp, "^@ENDFOR$")) {

      if (length(loop_stack) == 0) {
        stoperr("preproc", "in '{keyword}' block: '@ENDFOR' has to follow '@FOR()'.")
      }

      current_loop = loop_stack[[length(loop_stack)]]
      loop_stack = loop_stack[-length(loop_stack)]

      expanded = expand_for_loop(current_loop)

      if (length(loop_stack) > 0) {
        loop_stack[[length(loop_stack)]][["body"]] =
          c(loop_stack[[length(loop_stack)]][["body"]], expanded)
      } else {
        out = c(out, expanded)
      }

    } else {
      if (length(loop_stack) > 0) {
        loop_stack[[length(loop_stack)]][["body"]] =
          c(loop_stack[[length(loop_stack)]][["body"]], stringvec[ii])
      } else {
        out = c(out, stringvec[ii])
      }
    }
  }

  if (length(loop_stack) > 0) {
    stoperr("preproc", "in '{keyword}' block: Unclosed '@FOR' found. '@ENDFOR' is missing.")
  }

  return(out)
}

# helper function to expand a single @FOR loop
expand_for_loop = function(loop) {

  patterns = loop[["patterns"]]
  repls    = loop[["repls"]]
  body     = loop[["body"]]

  if (length(body) == 0) {
    return(character(0))
  }

  out = character(0)

  if (length(repls) == 1) {
    for (myrepl in repls[[1]]) {
      for (line in body) {
        out = c(out, mathrepl(line, patterns[1], myrepl))
      }
    }
  } else {
    grid_input = repls
    names(grid_input) = patterns

    repl_grid = expand.grid(grid_input, stringsAsFactors = FALSE)

    for (row_idx in seq_len(nrow(repl_grid))) {
      for (line in body) {
        temp_str = line

        for (col_idx in seq_len(ncol(repl_grid))) {
          temp_str = mathrepl(temp_str, patterns[col_idx], repl_grid[row_idx, col_idx])
        }

        out = c(out, temp_str)
      }
    }
  }

  return(out)
}

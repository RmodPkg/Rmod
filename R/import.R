# ++++++++++++++++++++++++++++ import functions ++++++++++++++++++++++++++++++ #
# put functions related to importing other model files to Rmod

# TODO: warning for ignored "log" or "deflator" specification
# TODO: do more testing (try to import a variety of mod files)

#' @title Convert multiple Dynare mod files to Rmod files
#'
#' @description Convert all Dynare `.mod` files in a directory to `.Rmod` files.
#' Wraps `importmod()` to process every `.mod` file in the directory.
#'
#' @param indir Directory containing `.mod` files to be converted.
#'
#' @param outdir Directory where converted `.Rmod` files will be saved.
#' If missing or `NULL`, uses the same directory as `indir`.
#'
#' @param recursive If `TRUE` also looks at sub-directories for `.mod` files.
#' Uses the same sub-directory structure for outputs as well. (default = `FALSE`)
#'
#' @param verbose If `FALSE` only reports errors but no successes. (default = `TRUE`)
#'
#' @inherit importmod params
#'
#' @returns Invisibly returns a list of successfully converted file paths.
#'
#' @examples
#' # Convert all mod files in current directory to Rmod files
#' \dontrun{
#' mod2Rmod("path/to/mod/files", "path/to/output")
#' }
#'
#' @export
mod2Rmod = function(indir,
                    outdir,
                    overwrite = FALSE,
                    recursive = FALSE,
                    annotate = FALSE,
                    macros = c("expand", "Rmod"),
                    verbose = TRUE) {

  macros = match.arg(macros)

  out = batch_convert_files(
    indir      = indir,
    outdir     = if (missing(outdir)) NULL else outdir,
    in_ext     = "mod",
    out_ext    = "Rmod",
    recursive  = recursive,
    verbose    = verbose,
    convert_fn = function(in_file, file_outdir) {
      importmod(in_file,
                outdir = file_outdir,
                overwrite = overwrite,
                annotate = annotate,
                macros = macros)
    }
  )

  return(invisible(out))
}

#' @title Import a Dynare mod file
#'
#' @description Import a Dynare `.mod` file and convert it to an `.Rmod` file.
#'
#' @details The function applies basic conversion heuristics focused on variable
#' declaration and the model block.
#'
#' The aim is to automate simple but time-consuming conversion steps as a starting
#' point for further manual translation efforts.
#'
#' `importmod` expects a grammatically valid Dynare `.mod` file and will not catch
#' Dynare syntax errors in a meaningful way. It supports basic conversion
#' of Dynare pre-processor instructions (`@#define`, `@#for`, `@#if`, `@#include`,
#' `@{...}`); see argument `macros`. Macros are evaluated before anything else, i.e.
#' variable and parameter declarations, loops and conditionals are fully expanded.
#' Unsupported directives are reported as warnings and kept as `#!` comments.
#'
#' Each equation is labelled with the endogenous variable it is assigned to. The assignment
#' is based on the left-hand side of the equation where possible and on a matching
#' heuristic otherwise, so labels should be reviewed manually.
#'
#' It strips the file of existing user comments and creates comments for the
#' non-translated bits and pieces.
#'
#' @param infile Name and location of `.mod` file to be imported.
#'
#' @param outfile Name and location of resulting `.Rmod` file written to disk.
#' Uses the same name as `infile` with `Rmod` file extension if missing.
#' Skips writing to file if set to `NULL`.
#'
#' @param outdir Uses the same name as `infile` with `Rmod` file extension and
#' writes to given `outdir` directory. If this argument is used, it invalidates
#' whatever was passed via `outfile`. (default = missing)
#'
#' @param overwrite Overwrites an already existing `.Rmod` file. (default = `FALSE`)
#'
#' @param annotate If `TRUE` adds a comment with additional information parsed
#' from the `.mod` file above each model equation and an empty line below. (default = `FALSE`)
#'
#' @param macros How to treat Dynare macro directives (`@#define`, `@#for`, `@#if`, `@#include`, `@{...}`).
#' `"expand"` evaluates all macros during import, i.e. the resulting `.Rmod` file is free of loops
#' (default). `"Rmod"` (experimental) additionally tries to keep loops over complete model equations as
#' Rmod `@FOR` loops. Loops that cannot be translated safely (e.g. sums spanning several lines, or
#' loops whose equations are not symmetric across iterations) are expanded.
#'
#' @param defines Named list of macro variables (like Dynare's `-D` option), e.g. `list(n = 3)`.
#' They take precedence over `@#define` directives in the `.mod` file. (default = `list()`)
#'
#' @returns A string vector of the converted `.Rmod` file (invisibly).
#'
#' @examples
#'
#' # Create a simple (temporary) Dynare mod file
#' mymodel = "
#'   var k;
#'   parameters delta;
#'   varexo i;
#'
#'   delta = 0.05;
#'
#'   model;
#'     k = k(-1)*(1 - delta) + i;
#'   end;
#'
#'   initval;
#'     i = 0.2;
#'   end;
#'   "
#'
#' myfile = tempfile(fileext = ".mod")
#' writeLines(mymodel, myfile)
#'
#' # Import mod file and write to terminal instead of file
#' writeLines(importmod(myfile, outfile = NULL))
#'
#' @export
importmod = function(infile,
                     outfile,
                     outdir,
                     overwrite = FALSE,
                     annotate = FALSE,
                     macros = c("expand", "Rmod"),
                     defines = list()) {

  macros = match.arg(macros)

  modfile = readmod(infile, rmlines = FALSE)
  modfile_lines = modfile$str

  expanded = macro_expand(modfile$str, defines = defines, fold = (macros == "Rmod"),
                          basedir = dirname(normalizePath(infile)), src = basename(infile))

  for (w in expanded$warn) warning("[" %+% basename(infile) %+% "] " %+% w, call. = FALSE)

  modfile$str = expanded$text

  modfileref = new.env()
  modfileref$modfile = modfile

  modlist = list()

  modlist$model   = modextract(modfileref, "model", ends = TRUE)
  modlist$shocks  = modextract(modfileref, "shocks", ends = TRUE)  # not used
  modlist$initval = modextract(modfileref, "initval", ends = TRUE)

  modlist$var     = modextract(modfileref, "var")
  modlist$predets = modextract(modfileref, "predetermined_variables")
  modlist$params  = modextract(modfileref, "parameters")
  modlist$varexo  = modextract(modfileref, "(?:varexo|varexo_det)")

  mod_vars    = modsplitinfo(modlist$var)
  mod_predets = modsplitinfo(modlist$predets)
  mod_params  = modsplitinfo(modlist$params)
  mod_exovars = modsplitinfo(modlist$varexo)

  stm = collect_model_stmts(expanded$recs)

  tmp = extract_on_the_fly_decl(stm$inst)

  tmp_vars    = tmp$decl[which(tmp$decl[, "type"] == "e"), "var"] |> stats::na.omit() |> setdiff(mod_vars[, "name"])
  tmp_params  = tmp$decl[which(tmp$decl[, "type"] == "p"), "var"] |> stats::na.omit() |> setdiff(mod_params[, "name"])
  tmp_exovars = tmp$decl[which(tmp$decl[, "type"] == "x"), "var"] |> stats::na.omit() |> setdiff(mod_exovars[, "name"])

  if ({nn = length(tmp_vars)} > 0)
    mod_vars = rbind(mod_vars,
                     data.frame("name" = tmp_vars,
                                "description" = rep(NA_character_, nn),
                                "latex" = rep(NA_character_, nn),
                                "attrib" = rep(NA_character_, nn))
                     )

  if ({nn = length(tmp_params)} > 0)
    mod_params = rbind(mod_params,
                       data.frame("name" = tmp_params,
                                  "description" = rep(NA_character_, nn),
                                  "latex" = rep(NA_character_, nn),
                                  "attrib" = rep(NA_character_, nn))
                       )

  if ({nn = length(tmp_exovars)} > 0)
    mod_exovars = rbind(mod_exovars,
                        data.frame("name" = tmp_exovars,
                                   "description" = rep(NA_character_, nn),
                                   "latex" = rep(NA_character_, nn),
                                   "attrib" = rep(NA_character_, nn))
                        )

  unfold = character(0)

  repeat {
    mod_model = convert_model(stm, tmp$model, mod_vars, mod_exovars, mod_predets, tmp$comments, basename(infile))
    if (is.null(mod_model) || length(mod_model$bad_keys) == 0) break
    unfold   = union(unfold, mod_model$bad_keys)
    expanded = macro_expand(modfile_lines, defines = defines, fold = TRUE, unfold = unfold,
                            basedir = dirname(normalizePath(infile)), src = basename(infile))
    stm = collect_model_stmts(expanded$recs)
  }

  if (is.null(mod_model)) mod_model = list(model = character(0), annot = NULL)

  if (annotate) {
    txt_model = annot_block(mod_model$model, mod_model$annot, append = FALSE, emptyline = TRUE)
  } else {
    txt_model = mod_model$model
  }

  mod_calib = convert_calib(modfileref, modlist$initval, mod_params, mod_exovars, init_to_zero = mod_exovars[, "name"])

  if (annotate) {
    txt_calib = annot_block(mod_calib$calib, mod_calib$annot, append = TRUE)
  } else {
    txt_calib = mod_calib$calib
  }

  if (length(modlist$shocks) > 0) modlist$shocks = c("shocks", modlist$shocks, "end")

  modlist$rest    = c(modfileref$modfile$str, modlist$shocks)
  txt_rest        = modlist$rest
  exist_comment   = strdet(txt_rest, "^#!")
  txt_rest[!exist_comment] = "#! " %+% txt_rest[!exist_comment]

  txt_header =  c("### Automatically generated by Rmod v" %+% packageVersion("Rmod"),
                  "### Time stamp: " %+% Sys.time(),
                  "### Converted from: " %+% basename(infile),
                  "### See original file for copyright information.")

  txt = c(txt_header, "", "model:", "", "  " %+% txt_model, "", "calib:", "", "  " %+% txt_calib)

  if (length(txt_rest) > 0)
    txt = c(txt, "", "#! < --- unprocessed code below --- >", "#!", txt_rest)

  if (!missing(outdir)) {
    outfile = file.path(outdir, paste0(tools::file_path_sans_ext(basename(infile)), ".Rmod"))
  } else {

    if (missing(outfile)) { # use default name (same as *.mod just *.Rmod)
      outfile = file.path(dirname(infile), paste0(tools::file_path_sans_ext(basename(infile)), ".Rmod"))
    }

    if (is.null(outfile)) { # skip writing outfile
      return(invisible(txt))
    }

    outfile = if (dirname(outfile) != ".") outfile else file.path(dirname(infile), outfile)
  }

  if (file.exists(outfile) && (!overwrite)) stop(".Rmod file already exists! Use 'overwrite = TRUE'.")

  if (!dir.exists(dirname(outfile))) dir.create(dirname(outfile))
  writeLines(txt, outfile)

  return(invisible(txt))
}

cleanmod = function(instring, rmemptylines = FALSE) {

  comments = c("%", "//")

  instring = mathrepl(instring, "\t", " ")
  instring = strrepl(instring, "^\\s*", "")

  for (jj in seq_along(comments)) {
    instring = strrepl(instring, comments[jj] %+% "(.*)", "")
  }

  instring = paste0(instring, collapse = "\n") |>
    strrepl("(?s)/\\*.*?\\*/", " ") |>
    strsplit("\n") |> unlist() |> trimws()

  if (rmemptylines) instring = instring[instring != ""]

  return(instring)
}

readmod = function(infile, rmlines = FALSE) {

  if (tolower(tools::file_ext(basename(infile))) != "mod")
    stop("'infile' requires the file extension '.mod'.", call. = FALSE)

  filelist = list()

  filelist$location    = if (dirname(infile) != ".") infile else file.path(getwd(), infile)

  .err  = NULL
  .warn = NULL

  # read mod file
  filelist$path        = dirname(filelist[["location"]])
  filelist$modname     = basename(filelist[["location"]]) |> strrepl("\\.mod$", "")
  filelist$str_raw     = tryCatch(withCallingHandlers(
    readLines(filelist[["location"]]),
    warning = function(w) {
      .warn <<- w
      invokeRestart("muffleWarning")
    }),
    error = function(e) {.err <<- e})

  # readLines throws error if file not found, but useful message has to be extracted from warning
  if (!is.null(.err) && !is.null(.warn)) stop(.warn[[1]], call. = FALSE)

  filelist$str         = cleanmod(filelist[["str_raw"]], rmlines)

  return(filelist)
}

modextract = function(env, keyword, ends = FALSE) {

  stringvec = env$modfile$str

  beginpattern = keyword %+% "\\b\\s*(?:\\([^)]*\\))?" %+% ifelse(ends, ";", "")
  endpattern   = ifelse(ends, "\\bend;", ";")

  pattern = "(?s)\\n" %+% beginpattern %+% ".*?" %+% endpattern

  stringvec = c("", stringvec) |> paste0(collapse = "\n")

  out = strextr(stringvec, pattern) |> unlist()

  attrib = ifelse(
    strdet(out, keyword %+% "\\s*\\("),
    strextr0(out, "\\(([^)]*)\\)") |> getbracket(),
    "")

  out = out |>
    strrepl("^\\n" %+% beginpattern, "") |>
    strrepl(endpattern %+% "$", "")

  attr(out, "attrib") = attrib

  if (keyword %in% c("model", "initval", "shocks")) {
    if (length(out) == 0) {
      out = character(0)
    } else {
      out = out |> strsplit(";") |> unlist() |> strsplit("\\n\\n") |> unlist() |>
        strrepl("\\s*\\n\\s*", " ") |> trimws() |> remove_duplicate_empty_rows()
    }
  } else {
    out = out |> strsplit2()
  }

  new_modfile_str = strrepl(stringvec, pattern, "") |> strsplit("\\n") |> unlist()
  new_modfile_str = new_modfile_str[new_modfile_str != ""]

  env$modfile$str = new_modfile_str

  return(out)
}

modsplitinfo = function(stringvec) {

  out = data.frame("name" = character(0),
                   "description" = character(0),
                   "latex" = character(0),
                   "attrib" = character(0))

  attrib = attr(stringvec, "attrib")
  attrib[attrib == ""] = NA_character_

  stopifnot(length(stringvec) == length(attrib))

  row_ind = 0

  for (i in seq_along(stringvec)) {
    item = stringvec[i]
    if (strdet(item, "^@")) next
    item_attrib = attrib[i]
    if (strdet(item, "^\\$.*")) {
      if (row_ind > 0) out[row_ind, "latex"] = item
    } else if (strdet(item, "^\\(.*")) {
      if (row_ind > 0) out[row_ind, "description"] = item
    } else {
      out = rbind(out, data.frame("name" = item,
                                  "latex" = NA_character_,
                                  "description" = NA_character_,
                                  "attrib" = item_attrib))
      row_ind = row_ind + 1
    }
  }

  out[, "name"]        = strrepl(out[, "name"], ",$", "")
  out[, "description"] = strrepl(out[, "description"], ",$", "")
  out[, "latex"]       = strrepl(out[, "latex"], ",$", "")
  out[, "attrib"]      = strrepl(out[, "attrib"], ",$", "")

  return(out)
}

# splits w.r.t. "\\s+", protects spaces in brackets, also splits attribute "attrib"
strsplit2 = function(x) {

  nn = length(x)
  attrib = attr(x, "attrib")

  if (!is.null(attrib)) {
    stopifnot(length(attrib) == nn)
  }

  out = character(0)
  out_attrib = character(0)

  for (j in seq_along(x)) {

    xj = x[[j]]

    # protect '...'
    patterns = strextr(xj, "\\'(.*?)\\'") |> unlist()
    replacements = strrepl(patterns, "\\s+", "\uE001")

    for (i in seq_along(patterns)) {
      xj = mathrepl(xj, patterns[i], replacements[i])
    }

    # protect $...$
    patterns = strextr(xj, "\\$(.*?)\\$") |> unlist()
    replacements = strrepl(patterns, "\\s+", "\uE001")

    for (i in seq_along(patterns)) {
      xj = mathrepl(xj, patterns[i], replacements[i])
    }

    # protect (...)
    patterns = strextr(xj, "\\((.*?)\\)") |> unlist()
    replacements = strrepl(patterns, "\\s+", "\uE001")

    for (i in seq_along(patterns)) {
      xj = mathrepl(xj, patterns[i], replacements[i])
    }

    tmp = strsplit(xj, "\\s+") |> unlist()
    tmp = strrepl(tmp, "\uE001", " ")

    # drop empty tokens
    nonempty = tmp != ""
    tmp = tmp[nonempty]

    out = c(out, tmp)

    if (!is.null(attrib)) {
      out_attrib = c(out_attrib, rep(attrib[j], length(tmp)))
    }
  }

  if (!is.null(attrib)) {
    attr(out, "attrib") = out_attrib
  }

  return(out)
}

# stm: list(inst, sym, blank, ctx) of model statements; inst_clean: inst after removing tags (see extract_on_the_fly_decl)
# returns converted model lines, annotation and keys of folded loops which could not be verified
convert_model = function(stm, inst_clean, vars, exovars, predets, comments, infile) {

  nn = length(inst_clean)

  if (nn == 0) return(NULL)

  inst = inst_clean
  sym  = extract_on_the_fly_decl(stm$sym)$model
  ctx  = stm$ctx

  is_interim_term = strdet(inst, "^#")

  # append missing '='
  miss_equal = !strdet(inst, "=")
  inst[miss_equal] = paste(inst[miss_equal], "= 0")
  sym[miss_equal]  = paste(sym[miss_equal], "= 0")

  endo     = vars[, "name"]
  allnames = c(endo, exovars[, "name"])

  inst_t = inst
  sym_t  = sym
  bad    = rep(FALSE, nn)
  words  = vector("list", nn)
  lags   = vector("list", nn)

  for (i in seq_len(nn)) {
    wi = extract_words(inst[i])
    ws = extract_words(sym[i])
    words[[i]] = wi
    flags = wi %in% allnames
    ti = tag_time_index(inst[i], flags)
    inst_t[i] = ti$text
    lags[[i]] = ti$lag
    if (length(ws) != length(wi)) {
      bad[i] = TRUE
    } else {
      sym_t[i] = tag_time_index(sym[i], flags)$text
    }
  }

  # equation <-> variable matching
  eq_ind = which(!is_interim_term)
  cands  = vector("list", length(eq_ind))
  rank0  = rep(NA_character_, length(eq_ind))

  for (k in seq_along(eq_ind)) {
    i = eq_ind[k]
    is_endo = words[[i]] %in% endo
    ord = c(which(is_endo & lags[[i]] %in% 0L), which(is_endo & !(lags[[i]] %in% 0L)))
    cands[[k]] = unique(words[[i]][ord])

    lhs = substr(inst[i], 1, regexpr("(?<![=<>!])=(?!=)", inst[i], perl = TRUE) - 1)
    m = regmatches(lhs, regexec("^\\s*([A-Za-z_][A-Za-z0-9_]*)\\s*(?:\\(\\s*([+-]?)\\s*(\\d+)\\s*\\))?\\s*$", lhs, perl = TRUE))[[1]]
    if (length(m) > 0 && m[2] %in% endo) {
      lag0 = (m[4] == "") || as.integer(m[4]) == 0L
      if (lag0 || m[2] %in% predets[, "name"]) rank0[k] = m[2]
    }
  }

  matched = match_equations_to_vars(cands, rank0)

  n_eq = length(eq_ind)
  if (nrow(vars) > n_eq) warning("[" %+% infile %+% "] There are more endogenous variables than equations!", call. = FALSE)
  if (nrow(vars) < n_eq) warning("[" %+% infile %+% "] There are fewer endogenous variables than equations!", call. = FALSE)
  if (anyNA(matched)) warning("[" %+% infile %+% "] Could not assign an endogenous variable to every equation (labelled '??')!", call. = FALSE)

  label_inst = rep(NA_character_, nn)
  label_sym  = rep(NA_character_, nn)

  for (k in seq_along(eq_ind)) {
    i = eq_ind[k]
    v = matched[k]
    if (is.na(v)) {
      label_inst[i] = "??"; label_sym[i] = "??"
      next
    }
    suffix = if (v %in% predets[, "name"]) "|predet" else ""
    label_inst[i] = v %+% suffix
    pos = which(words[[i]] == v)[1]
    ws  = extract_words(sym[i])
    label_sym[i] = (if (length(ws) >= pos) ws[pos] else v) %+% suffix
  }

  # verify folded statements
  for (i in seq_len(nn)) {
    if (length(ctx[[i]]) == 0) next
    if (instantiate_loop_vars(sym_t[i], ctx[[i]]) != inst_t[i]) bad[i] = TRUE
    if (!is.na(label_sym[i]) && instantiate_loop_vars(label_sym[i], ctx[[i]]) != label_inst[i]) bad[i] = TRUE
  }

  # all instances of a folded statement must share the same label template
  has_ctx = which(lengths(ctx) > 0)
  if (length(has_ctx) > 0) {
    grp = vapply(has_ctx, function(i) paste(c(vapply(ctx[[i]], function(x) x[["key"]], character(1)), sym_t[i]), collapse = "|"), character(1))
    ntempl = tapply(label_sym[has_ctx], grp, function(x) length(unique(x)))
    bad[has_ctx[grp %in% names(ntempl)[ntempl > 1]]] = TRUE
  }

  bad_keys = unique(vapply(ctx[which(bad)], function(x) x[[1]][["key"]], character(1)))

  # assemble output
  out  = character(0)
  ann  = list()
  open = numeric(0)
  comment_pos = comments[, "pos"]

  add = function(txt, annot_row = c(NA_character_, NA_character_, NA_character_, NA_character_)) {
    out[length(out) + 1] <<- txt
    ann[[length(ann) + 1]] <<- annot_row
  }

  for (i in seq_len(nn)) {

    cc = ctx[[i]]
    if (!all(vapply(cc, function(x) x[["idx"]] == 1, logical(1)))) next

    occs = vapply(cc, function(x) x[["occ"]], numeric(1))

    while (length(open) > 0 && !identical(open, occs[seq_along(open)])) {
      add(strrep("  ", length(open) - 1) %+% "@ENDFOR")
      open = open[-length(open)]
    }

    if (isTRUE(stm$blank[i]) && length(out) > 0) add("")

    while (length(open) < length(cc)) {
      lp = cc[[length(open) + 1]]
      add(strrep("  ", length(open)) %+% "@FOR(@" %+% lp[["vars"]] %+% " = " %+% fmt_for_values(lp[["vals"]]) %+% ")")
      open = c(open, lp[["occ"]])
    }

    indent = strrep("  ", length(cc))

    if (is_interim_term[i]) {
      txt = gsub("^#", "", sym_t[i])
      txt = gsub("=", ":=", txt) |> trimws()
      add(indent %+% txt)
    } else {
      lab = label_sym[i]
      base = sub("\\|predet$", "", label_inst[i])
      pos = which(endo == base)
      row = c(NA_character_, NA_character_, NA_character_, NA_character_)
      if (length(pos) > 0) row[2:4] = as.character(unlist(vars[pos[1], 2:4]))
      if (i %in% comment_pos) row[1] = comments[min(which(comment_pos == i)), "comments"]
      add(indent %+% lab %+% ": " %+% sym_t[i], row)
    }
  }

  while (length(open) > 0) {
    add(strrep("  ", length(open) - 1) %+% "@ENDFOR")
    open = open[-length(open)]
  }

  annot = data.frame("eq.name"    = vapply(ann, function(x) x[1], character(1)),
                     "var.desc"   = vapply(ann, function(x) x[2], character(1)),
                     "var.latex"  = vapply(ann, function(x) x[3], character(1)),
                     "var.attrib" = vapply(ann, function(x) x[4], character(1)))

  return(list("model" = out, "annot" = annot, "bad_keys" = bad_keys))
}

# emptyline only relevant if append == FALSE
annot_block = function(stringvec, annot, append = FALSE, emptyline = TRUE) {

  collapse_comment = function(val, name) {
    if (all(is.na(val))) {
      NA_character_
    } else {
      "# " %+% paste0(paste0(name[!is.na(val)], " = ", shQuote(val[!is.na(val)])), collapse = ", ")
    }
  }

  comments = apply(annot, 1, function(row) collapse_comment(row, names(annot)))

  if (append) {
    out = stringvec
    out[!is.na(comments)] = blanks(out[!is.na(comments)], max(nchar(out[!is.na(comments)])) + 1) # align vertically
    out[!is.na(comments)] = out[!is.na(comments)] %+% " " %+% comments[!is.na(comments)]
  } else {
    if (emptyline) {
      out = as.vector(rbind(comments, stringvec, rep("", length(stringvec))))
    } else {
      out = as.vector(rbind(comments, stringvec))
    }
  }

  return(out[!is.na(out)] |> remove_duplicate_empty_rows())
}

extract_on_the_fly_decl = function(stringvec) {

  decl     = data.frame("var"      = character(0), "type" = character(0))
  comments = data.frame("comments" = character(0), "pos"  = integer(0))

  # tags
  tags = strextr(stringvec, "\\[.*?\\]") |> unlist()

  if ({mm = length(tags)} > 0) { # nolint
    is_tag = which(strdet(stringvec, "\\[.*?\\]"))

    for (i in seq_along(tags)) {
      tmp_name = strextr0(tags[i], "\\bname\\s*=\\s*'.*?'")
      tmp_endo = strextr0(tags[i], "\\bendogenous\\s*=\\s*'.*?'")

      if (length(tmp_name) > 0) {
        stringvec = mathrepl0(stringvec, tags[i], "")
        comments = rbind(comments,
                         data.frame("comments" = strextr0(tmp_name, "(?<=')(.+?)(?=')"),
                                    "pos" = is_tag[i])
                         )
      }

      if (length(tmp_endo) > 0) {
        decl = rbind(decl,
                     data.frame("var" = strextr0(tmp_endo, "(?<=')(.+?)(?=')"),
                                "type" = "e")
                     )
      }
    }
  }

  # annotation
  annot = strextr(stringvec, "\\b[A-Za-z0-9_]+\\|(e|x|p)") |> unlist()

  if ({nn = length(annot)} > 0) {
    decl_tmp = data.frame("var" = character(nn), "type" = character(nn))
    for (i in seq_along(annot)) {
      tmp_split = strsplit(annot[i], "\\|") |> unlist()
      decl_tmp[i, "var"]   = tmp_split[1]
      decl_tmp[i, "type"]  = tmp_split[2]
      stringvec = mathrepl(stringvec, annot[i], tmp_split[1])
    }
    decl = rbind(decl, decl_tmp)
  }

  return(list("model" = stringvec, "decl" = decl, "comments" = comments))
}

convert_calib = function(modfileref, initval, params, exovars, init_to_zero = character(0)) {

  stringvec = modfileref$modfile$str

  err_comm = strdet(stringvec, "^#!")
  stringvec[err_comm] = stringvec[err_comm] %+% ";"
  stringvec = paste0(stringvec, collapse = " ") |> strsplit(";") |>
    unlist() |> trimws()

  if (nrow(params) + nrow(exovars) == 0) {
    return(list("calib" = character(0),
                "annot" = data.frame("eq.name" = character(0),
                                     "var.desc" = character(0),
                                     "var.latex" = character(0),
                                     "var.attrib" = character(0))))
  }

  vars = cbind(rbind(params, exovars), "value" = NA_character_, "interim" = FALSE)
  nn   = nrow(vars)

  for (i in seq_len(nn)) {

    found = strdet(stringvec, "^" %+% vars[i, "name"] %+% "\\s*=")

    if (sum(found) == 0) next

    pos = which(found)[1]
    value = getrhs(stringvec[pos])
    stringvec = stringvec[-pos]
    vars[i, "value"] = value

  }

  for (i in seq_len(nn)) {

    found = strdet(initval, "^" %+% vars[i, "name"] %+% "\\s*=")

    if (sum(found) == 0) next

    pos = which(found)[1]
    value = getrhs(initval[pos])
    initval = initval[-pos]
    vars[i, "value"] = value

  }

  undefined_terms = getuwords(vars[, "value"])
  defined_terms   = vars[, "name"]

  while (TRUE) {

    added = FALSE
    undefined_terms = undefined_terms |> setdiff(defined_terms)

    for (i in seq_along(undefined_terms)) {
      term = undefined_terms[i]
      found = strdet(stringvec, "^" %+% term %+% "\\s*=")
      if (sum(found) == 0) next

      pos = which(found)[1]
      value = getrhs(stringvec[pos])
      stringvec = stringvec[-pos]
      vars = rbind(vars, data.frame("name"  = term,
                                    "latex" = NA_character_,
                                    "description" = NA_character_,
                                    "attrib" = NA_character_,
                                    "value" = value,
                                    "interim" = TRUE))
      defined_terms = c(defined_terms, term)
      undefined_terms = c(undefined_terms, getuwords(vars[, "value"]))
      added = TRUE
    }

    if (!added) break
  }

  nn    = nrow(vars)
  annot = data.frame("eq.name" = rep(NA_character_, nn),
                     "var.desc" = vars[, "description"],
                     "var.latex" = vars[, "latex"],
                     "var.attrib" = vars[, "attrib"])

  vars[vars[, "name"] %in% init_to_zero & is.na(vars[, "value"]), "value"] = 0.0

  calib_text = paste0(vars[, "name"], ifelse(is.na(vars[, "value"]), "", paste0(ifelse(vars[, "interim"], " := ", " = "), vars[, "value"])))

  for (exovar in exovars[, "name"]) {
    calib_text = strrepl(calib_text, "\\b" %+% exovar %+% "\\b", exovar %+% "0")
  }

  modfileref$modfile$str = stringvec

  return(list("calib" = calib_text, "annot" = annot))
}

# collects model statements from macro expansion records
collect_model_stmts = function(recs) {
  is_stmt = vapply(recs, function(r) r$kind == "stmt", logical(1))
  recs = recs[is_stmt]
  return(list(inst  = vapply(recs, function(r) r$inst, character(1)),
              sym   = vapply(recs, function(r) r$sym, character(1)),
              blank = vapply(recs, function(r) isTRUE(r$blank), logical(1)),
              ctx   = lapply(recs, function(r) r$ctx)))
}

remove_duplicate_empty_rows = function(x) {
  is_empty = x == ""
  keep = !is_empty | c(TRUE, !head(is_empty, -1))
  return(x[keep])
}

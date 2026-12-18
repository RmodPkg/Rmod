# ++++++++++++++++++++++++++++ export functions ++++++++++++++++++++++++++++++ #
# put functions related to exporting Rmod models to other model files

#' @title Convert multiple Rmod files to Dynare mod files
#'
#' @description Convert all `.Rmod` files in a directory to Dynare `.mod` files.
#' Wraps `exportRmod()` to process every `.Rmod` file in the directory.
#'
#' @param indir Directory containing `.Rmod` files to be converted.
#'
#' @param outdir Directory where converted `.mod` files will be saved.
#' If missing or `NULL`, uses the same directory as `indir`.
#'
#' @param overwrite Overwrites an already existing `.mod` file. (default = `FALSE`)
#'
#' @param recursive If `TRUE` also looks at sub-directories for `.Rmod` files.
#' Uses the same sub-directory structure for outputs as well. (default = `FALSE`)
#'
#' @param verbose If `FALSE` only reports errors but no successes. (default = `TRUE`)
#'
#' @inherit exportRmod params
#'
#' @returns Invisibly returns a list of successfully converted file paths.
#'
#' @examples
#' # Convert all Rmod files in a directory to mod files
#' \dontrun{
#' Rmod2mod("path/to/Rmod/files", "path/to/output")
#' }
#'
#' @export
Rmod2mod = function(indir,
                    outdir,
                    overwrite = FALSE,
                    recursive = FALSE,
                    verbose = TRUE,
                    envir = parent.frame()) {

  out = batch_convert_files(
    indir      = indir,
    outdir     = if (missing(outdir)) NULL else outdir,
    in_ext     = "Rmod",
    out_ext    = "mod",
    recursive  = recursive,
    verbose    = verbose,
    convert_fn = function(in_file, file_outdir) {
      genRmodobj(in_file, envir = envir, verbose = FALSE, skip_jac = TRUE) |>
        exportRmodobj(outdir = file_outdir, overwrite = overwrite)
    }
  )

  return(invisible(out))
}

#' @title Convert an Rmod file to a Dynare mod file
#'
#' @description Convert a single `.Rmod` file to a Dynare `.mod` file.
#' Wraps `exportRmodobj()` to process a single `.Rmod` file.
#'
#' @param infile Name and location of `.Rmod` file to be converted.
#'
#' @param envir Environment where the `.Rmod` file is compiled before exporting.
#' (default = `parent.frame()`, i.e. the calling environment)
#'
#' @param verbose If `FALSE` only reports errors but no successes. (default = `FALSE`)
#'
#' @inheritParams exportRmodobj
#'
#' @returns Invisibly returns the converted `.mod` file content as a string vector.
#'
#' @examples
#' # Convert an Rmod file to a mod file
#' \dontrun{
#' exportRmod("rbc_habit.Rmod", outdir = "path/to/output")
#' exportRmod("rbc_habit.Rmod", outfile = "path/to/output/rbc_habit.mod")
#' }
#'
#' @export
exportRmod = function(infile,
                      outfile,
                      outdir,
                      overwrite = FALSE,
                      verbose = FALSE,
                      envir = parent.frame()) {

  return(invisible(genRmodobj(infile, envir = envir, verbose = verbose) |>
                     exportRmodobj(outfile = outfile, outdir = outdir, overwrite = overwrite)))
}

#' @title Export an Rmod object to a Dynare mod file
#'
#' @description Export an Rmod object to the Dynare `.mod` file format.
#'
#' @details The function converts a compiled Rmod object to a Dynare `.mod` file.
#' This means that Rmod pre-processing steps have already been applied at the moment
#' of translation. Pre-processing instructions are therefore not translated to
#' the Dynare `.mod` file, while they are when translating the other way around
#' from `.mod` to `.Rmod` using `importmod()`.
#'
#' The function strips the file of existing user comments and formatting.
#'
#' @param Rmodobj An Rmod object to be exported.
#'
#' @param outfile Name and location of resulting `.mod` file written to disk.
#' Uses the same name as original `.Rmod` file with `mod` file extension if missing.
#' Skips writing to file if set to `NULL`.
#'
#' @param outdir Uses the same name as original `.Rmod` file with `mod` file extension and
#' writes to given `outdir` directory. If this argument is used, it invalidates
#' whatever was passed via `outfile`. (default = missing)
#'
#' @param overwrite Overwrites an already existing `.mod` file. (default = `FALSE`)
#'
#' @returns A string vector of the converted `.mod` file (invisibly).
#'
#' @examples
#' # Convert an Rmod file to an Rmod object and then to a mod file
#' \dontrun{
#' my_model = compileRmod("rbc_habit.Rmod", run = "no_load")
#' exportRmodobj(my_model, outfile = "path/to/output/rbc_habit.mod")
#' }
#'
#' @export
exportRmodobj = function(Rmodobj, outfile, outdir, overwrite = FALSE) {

  infile = Rmodobj$file$location

  if (Rmodobj$model$is_multidim) stop(paste0("[", basename(infile), "] uses multi-dimensional variables, which is not supported by Dynare."))

  vars = c(Rmodobj$vars$names, Rmodobj$func$names)
  params = Rmodobj$params$attrib[which(Rmodobj$params$attrib[, "dim"] == 0), "name"]
  varexo = Rmodobj$params$attrib[which(Rmodobj$params$attrib[, "dim"] == 1), "name"]

  predets  = Rmodobj$predets$names
  modelstr = Rmodobj$model$loop_str
  modelstr = paste0(modelstr, " = 0;")

  # need to do function handling first
  if (length(Rmodobj$func$str) > 0) {

    make_unique_suffix = function(x) {
      counts          = integer(length(x))
      for (grp in split(seq_along(x), x)) counts[grp] = seq_along(grp)
      ifelse(counts == 1, x, paste0(x, "_", counts - 1))
    }

    fn_calls = NULL

    temp_env = new.env()
    assign(".use_interm_terms", FALSE, envir = temp_env)

    for (myfun in Rmodobj$func$str) {
      eval(parse(text = myfun), envir = temp_env)
    }

    for (myfun in Rmodobj$func$names) {
      fn_calls = c(fn_calls, extract_func_calls(parse(text = modelstr), myfun))
    }

    fn_calls = unique(fn_calls)
    fn_calls_txt = sapply(fn_calls, deparse0)
    fn_names = sapply(fn_calls_txt, strextr0, pattern = "[^(]*")
    fn_names_unique = make_unique_suffix(fn_names)

    for (i in seq_along(fn_calls_txt)) {
      modelstr = mathrepl(modelstr, fn_calls_txt[i], fn_names_unique[i])
    }

    interim_terms = character(0)

    for (i in seq_along(fn_names)) {
      tmp_f = temp_env[[fn_names[i]]]
      tmp_args = as.list(match.call(tmp_f, fn_calls[[i]]))[-1]
      interim_terms = c(interim_terms,
                        do.call(substitute, list(body(tmp_f), tmp_args)))

    }
    modelstr = c(paste0("# ", fn_names_unique, " = ", interim_terms, ";"), "", modelstr)
  }

  modelstr = strrepl(modelstr, "\\btt\\s*\\+\\s*", "+")
  modelstr = strrepl(modelstr, "\\btt\\s*\\-\\s*", "-")
  modelstr = strrepl(modelstr, "\\[tt\\]", "")
  modelstr = strrepl(modelstr, "\\[([-+]?\\d+)\\]", "(\\1)")

  # warn if if/else occurs
  if_count = sum(strdet(modelstr, "\\bif\\b"))
  if (if_count > 0) {
    cli::cli_text("[{infile}] {if_count} line{?/s} in the generated model block contain{?s/} 'if/else'.") |> cli::cli_fmt() |> warning(call. = FALSE)
  }

  init = data.frame("name" = c(params, varexo), "value" = NA)

  calib_init = data.frame("name"  = getlhs(Rmodobj$calib$value) |> strrepl("0$", ""),
                          "value" = getrhs(Rmodobj$calib$value))

  init_pos = match(calib_init[, "name"], init[, "name"])
  not_na_pos = which(!is.na(init_pos))
  init[init_pos[not_na_pos], "value"] = calib_init[not_na_pos, "value"]

  init_varexo = init[init[, "name"] %in% varexo,]
  init_params = init[init[, "name"] %in% params,]

  if (any({is_na = is.na(init_varexo[, "value"])})) {
    cli::cli_text("[{infile}] The generated init block contain{?s/} {sum(is_na)} NA value{?/s}.") |> cli::cli_fmt() |> warning(call. = FALSE)
  }
  if (any({is_na = is.na(init_params[, "value"])})) {
    cli::cli_text("[{infile}] The generated parameter block contain{?s/} {sum(is_na)} NA value{?/s}.") |> cli::cli_fmt() |> warning(call. = FALSE)
  }

  txt_init_varexo = paste0(init_varexo[, "name"], " = ", init_varexo[, "value"], ";")
  txt_init_varexo = c("initval;", "  " %+% txt_init_varexo, "end;")

  txt_init_params = paste0(init_params[, "name"], " = ", init_params[, "value"], ";")

  txt_header =  c("%%% Automatically generated by Rmod v" %+% packageVersion("Rmod"),
                  "%%% Time stamp: " %+% Sys.time(),
                  "%%% Converted from: " %+% basename(infile),
                  "%%% See original file for copyright information.")

  var_sep = " " # ", " # variable separator in declaration

  txt_vars    = if (length(vars) > 0)    paste0("var ", paste0(vars, collapse = var_sep), ";") else NULL
  txt_params  = if (length(params) > 0)  paste0("parameters ", paste0(params, collapse = var_sep), ";") else NULL
  txt_varexo  = if (length(varexo) > 0)  paste0("varexo ", paste0(varexo, collapse = var_sep), ";") else NULL
  txt_predets = if (length(predets) > 0) paste0("predetermined_variables ", paste0(predets, collapse = var_sep), ";") else NULL

  txt_model = c("model;", "  " %+% modelstr, "end;")

  txt = c(txt_header, "",
          if (!is.null(txt_vars)) c(txt_vars, "") else NULL,
          if (!is.null(txt_predets)) c(txt_predets, "") else NULL,
          if (!is.null(txt_varexo)) c(txt_varexo, "") else NULL,
          if (!is.null(txt_params)) c(txt_params, "") else NULL,
          if (!is.null(txt_params)) c(txt_init_params, "") else NULL,
          txt_model,
          "",
          txt_init_varexo
         )

  if (!missing(outdir)) {
    outfile = file.path(outdir, paste0(tools::file_path_sans_ext(basename(infile)), ".mod"))
  } else {

    if (missing(outfile)) { # use default name (same as *.Rmod just *.mod)
      outfile = file.path(dirname(infile), paste0(tools::file_path_sans_ext(basename(infile)), ".mod"))
    }

    if (is.null(outfile)) { # skip writing outfile
      return(invisible(txt))
    }

    outfile = if (dirname(outfile) != ".") outfile else file.path(dirname(infile), outfile)
  }

  if (file.exists(outfile) && (!overwrite)) stop(".mod file already exists! Use 'overwrite = TRUE'.")

  if (!dir.exists(dirname(outfile))) dir.create(dirname(outfile))
  writeLines(txt, outfile)

  return(invisible(txt))
}

# ++++++++++++++++++++++++++++ support functions +++++++++++++++++++++++++++++ #
# put self-contained functions here that could easily be used outside of Rmod

# color-formatted output
fmterr  = function(x) cli::col_red(cli::style_bold(x))
fmtlin  = function(x) cli::col_cyan(x)
fmtcode = function(x) cli::make_ansi_style("#B2B2B2")(x) # cli::make_ansi_style("#B2B2B2") must not be evaluated during installation [limited color palette], but only during run-time
fmthint = function(x) fmtcode(cli::style_italic(x))

# cat with width
catw    = function(..., width = getOption("width")) {
  cat(paste0(...) |> strwrap(width = width, simplify = FALSE) |> unlist(), sep = "\n  ")
}

# replace patterns in string vector
strrepl0 = function(stringvec, pattern, replacement) sub(pattern, replacement, stringvec, perl = TRUE)
strrepl  = function(stringvec, pattern, replacement) gsub(pattern, replacement, stringvec, perl = TRUE)

# replace patterns in string vector (no regex)
mathrepl0 = function(stringvec, pattern, replacement) sub(pattern, replacement, stringvec, fixed = TRUE)
mathrepl  = function(stringvec, pattern, replacement) gsub(pattern, replacement, stringvec, fixed = TRUE)

# extract only the first pattern from string
strextr0 = function(stringvec, pattern) {
  x = regmatches(stringvec, regexpr(pattern, stringvec, perl = TRUE))
  if (length(x) == 0) NA else x
}

# extract patterns from string vector
strextr = function(stringvec, pattern) regmatches(stringvec, gregexpr(pattern, stringvec, perl = TRUE))

# escape regex characters
escape_regex = function(x) gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", x)

# escape glue characters
escape_glue = function(x) gsub("([{}])", "\\1\\1", x)

# detect a pattern in a string vector
strdet = function(stringvec, pattern) grepl(pattern, stringvec, perl = TRUE)

# detect a pattern vector in a string
mstrdet = function(string, pattern) {
  if (length(string) != 1) stop("Input to be searched through must have length 1!")
  out = rep(NA, length(pattern))
  for (ii in seq_along(pattern)) out[ii] = grepl(pattern[ii], string, perl = TRUE)
  return(out)
}

# detect a pattern in a string vector (no regex)
mathdet = function(stringvec, pattern) grepl(pattern, stringvec, fixed = TRUE)

# split only with respect to first occurrence
strsplit0 = function(stringvec, pattern, fixed = FALSE, perl = FALSE)
  regmatches(stringvec, regexpr(pattern, stringvec, fixed = fixed, perl = perl), invert = TRUE)

# like deparse1 but trims spaces
deparse0 = function(x) paste(trimws(deparse(x)), collapse = " ")

# count a character in a string
strcount = function(string, pattern) length(strsplit(string, pattern, fixed = TRUE)[[1]]) - 1

# remove spaces from string vector
nospaces = function(stringvec) gsub("\\s*", "", stringvec)

# remove line breaks from string vector
nolinebreaks = function(stringvec) gsub("\\n", " ", stringvec)

# remove empty lines
noemptylines = function(stringvec) stringvec[which(trimws(stringvec) != "")]

# remove comments
nocomments = function(stringvec) {
  for (ii in seq_along(stringvec)) {
    stringvec[ii] = strrepl(stringvec[ii], "#.*$", "")
  }
  return(stringvec)
}

# count characters of a string ignoring spaces
nchar0 = function(string) nchar(nospaces(string))

# like setdiff() but keep duplicates
setrm = function(myset, toremove) {

  for (myremove in toremove) myset = myset[myset != myremove]

  return(myset)
}

# convert NULL to empty character vector
null2empty = function(input) if (is.null(input)) character(0) else input

# get left-hand-side of a string equation
getlhs = function(string, pattern = "(?<!=)=(?!=)") if (is.null(string)) character(0) else unlist(lapply(strsplit0(string, pattern, perl = TRUE), function(x) if (length(x) > 1) x[1] else "")) |> trimws()

# get right-hand-side of a string equation
getrhs = function(string, pattern = "(?<!=)=(?!=)") if (is.null(string)) character(0) else unlist(lapply(strsplit0(string, pattern, perl = TRUE), function(x) if (length(x) > 1) x[2] else "")) |> trimws()

# insert stringvec and blanks depending on string length
blanks = function(stringvec, pos = 12) return(paste0(stringvec, unlist(lapply(stringvec, function(x) strrep(" ", max(0, pos - nchar(x)))))))

# align vector of string equations w.r.t. equal sign
aligneq = function(stringvec) {

  stringvec = nospaces(stringvec)

  lhs = getlhs(stringvec)
  rhs = getrhs(stringvec)
  mm  = max(nchar(lhs))
  nn  = length(stringvec)
  out = NULL

  for (i in 1:nn) out = c(out, blanks(lhs[i], mm) %+% " = " %+% rhs[i])

  return(out)
}

# give TRUE if string can be evaluated to a numeric value (in the scope of base R
# and loaded packages, i.e. ignore potentially defined functions in user space)
is_val = function(string) {

  out = tryCatch(
    {is.numeric(eval(parse(text = string), envir = as.environment(search()[2]))) ||
     is.logical(eval(parse(text = string), envir = as.environment(search()[2])))}, # ignores .GlobalEnv
    error = function(e) {return(FALSE)}
  )
  return(out)
}

# give TRUE for each string in stringvec if it can be parsed (R-syntax check!)
isexpr = function(stringvec) {
  nn = length(stringvec)
  if (nn == 0) return(character(0))
  return(sapply(stringvec, isexpr_))
}

# give TRUE if a string can be parsed (R-syntax check!)
isexpr_ = function(string) {
  out = tryCatch(
    {is.expression(parse(text = string))},
    error = function(e) return(FALSE)
  )
  return(out)
}

# evaluate a vector of string expressions
evalvec = function(stringvec) {
  nn  = length(stringvec)
  if (nn == 0) return(character(0))
  out = rep(0.0, nn)

  for (ii in 1:nn) {
    tmp = eval(parse(text = stringvec[ii]))
    out[ii] = if (!is.null(tmp)) tmp else NA
  }

  return(out)
}

# sort a string matrix by the first column
sortdf = function(indf) indf[orderN(indf[, 1]), ]

# sort according to natural sort with 'C' collation (same on all platforms)
sortN = function(x, na.last = NA, decreasing = FALSE) {
  if (is.null(x)) return(NULL)
  return(x[orderN(x, na.last = na.last, decreasing = decreasing)])
}

# replace element i in vec1 with vec2
replace_at = function(vec1, vec2, i) {
  if (i < 1 || i > length(vec1)) stop("Index not contained in original vector.")
  if (i == 1) return(c(vec2, vec1[-1]))
  if (i == length(vec1)) return(c(vec1[-length(vec1)], vec2))
  c(vec1[1:(i - 1)], vec2, vec1[(i + 1):length(vec1)])
}

# argument check (not connected to actual function arguments like match.arg())
# choices is either a set of options or a function that evaluates to TRUE when called on arg
check.arg = function(arg, choices) {
  if (is.function(choices)) {
    if (!choices(arg)) stop(paste0("\n  '", substitute(choices), "(", substitute(arg), ")' should evaluate to 'TRUE'"))
  } else if (match(arg, choices, nomatch = 0L) == 0) {
    stop(paste0("\n  '", substitute(arg), "' should be one of ", paste0(shQuote(choices), collapse = ", ")))
  }
}

# order according to natural sort with 'C' collation (same on all platforms)
orderN = function(x, na.last = TRUE, decreasing = FALSE) {
  if (!is.character(x) || length(x) <= 1L) {
    return(order(x, na.last = na.last, decreasing = decreasing, method = "radix"))
  }

  x = enc2utf8(x)
  ok = !is.na(x)
  key = x
  m = gregexpr("[0-9]+", x[ok])
  lens = unlist(lapply(m, attr, "match.length"), use.names = FALSE)
  lens = lens[lens > 0L]

  if (length(lens) > 0L) {
    w = max(lens)
    tmp = x[ok]
    regmatches(tmp, m) = lapply(regmatches(tmp, m), function(nums) {
      if (length(nums) == 0L) nums else paste0(strrep("0", w - nchar(nums)), nums)
    })
    key[ok] = tmp
  }

  return(order(key, x, na.last = na.last, decreasing = decreasing, method = "radix"))
}

# retrieve compiler macro content
getMake = function(macroname) {
  Rbin     = file.path(Sys.getenv("R_HOME"), "bin", "R")
  suppressWarnings({out = system(paste(shQuote(Rbin), paste("CMD config", macroname)), intern = TRUE)})
  if (!is.null(attributes(out))) return(NULL)
  return(out)
}

# retrieve a make variable the way R CMD SHLIB sees it: Makeconf, then site and user Makevars
getMakevar = function(macroname) {
  arch = .Platform$r_arch
  makeconf_file = if (arch == "") file.path(R.home("etc"), "Makeconf") else file.path(R.home("etc"), arch, "Makeconf")
  files = c(makeconf_file, tools::makevars_site(), tools::makevars_user())
  files = files[file.exists(files)]

  tmp_mk = tempfile(fileext = ".mk")
  on.exit(unlink(tmp_mk))
  writeLines(c(paste("include", files), "print-var:", paste0("\t@echo $(", macroname, ")")), tmp_mk)

  out = suppressWarnings(tryCatch(system(paste(getMake("MAKE"), "-s -f", shQuote(tmp_mk), "print-var"), intern = TRUE, ignore.stderr = TRUE), error = function(e) NULL))
  if (is.null(out) || !is.null(attributes(out))) return("")
  return(trimws(paste(out, collapse = " ")))
}

# install local package
install_pkg = function(pkg_dir) {
  pkg_dir = normalizePath(pkg_dir, winslash = "/", mustWork = TRUE)

  exe_name = if (.Platform$OS.type == "windows") "R.exe" else "R"
  r_bin = file.path(R.home("bin"), exe_name)

  # construct tar ball name
  desc = read.dcf(file.path(pkg_dir, "DESCRIPTION"))
  pkg_name = desc[1, "Package"]
  pkg_version = desc[1, "Version"]
  tarball_name = paste0(pkg_name, "_", pkg_version, ".tar.gz")

  build_dir = tempfile("pkgbuild")
  dir.create(build_dir, showWarnings = FALSE)

  old_dir = setwd(build_dir)
  on.exit({
    setwd(old_dir)
    unlink(build_dir, recursive = TRUE)
  }, add = TRUE)

  # R CMD build
  build_status = system2(
    command = r_bin,
    args = c("CMD", "build", pkg_dir)
  )

  if (build_status != 0) {
    stop("Package build failed.")
  }
  if (!file.exists(tarball_name)) {
    stop(sprintf("Expected tarball '%s' was not created.", tarball_name))
  }

  # R CMD INSTALL
  install_status = system2(
    command = r_bin,
    args = c("CMD", "INSTALL", tarball_name)
  )

  if (install_status != 0) {
    stop("Package installation failed.")
  }
}

#' @title Get the current script name
#'
#' @description Get the current script name as a string if run from the terminal using `Rscript`.
#'
#' @details This allows running an `Rmod` file directly from the terminal instead of interactively.
#' For this to work, two steps are required.
#'
#' Add the following code to the top of your `Rmod` file:
#' ```
#'  #! /usr/bin/env Rscript
#'  Rmod::compileRmod(Rmod::thisfile()); quit("no")
#' ```
#' Note the `quit` as otherwise `Rscript` would try to interpret the rest of the `Rmod` file.
#' Next, mark the corresponding `Rmod` file as executable.
#' ```
#'  > chmod +x mymodel.Rmod
#' ```
#' Now the model file can be run from a terminal with bash support:
#' ```
#'  > ./mymodel.Rmod
#' ```
#'
#' @returns A string containing the current script name (or a zero-length character vector, `character(0)`, if run interactively).
#'
#' @export
thisfile = function() {
  args = commandArgs(trailingOnly = FALSE)
  file = regmatches(args, regexpr("(?<=\\=\\./).+$", args, perl = TRUE))
  return(file)
}

# boolean if input string is absolute path
is_absolute_path = function(path) {
  if (length(path) != 1L || is.na(path) || path == "") return(FALSE)
  path = gsub("\\\\", "/", path)
  path = normalizePath(path, mustWork = FALSE, winslash = "/")
  return(grepl("^(/|[A-Za-z]:/|\\\\\\\\)", path))
}

# path relative to input path
path_rel = function(path, start = ".") {
  p = normalizePath(path, winslash = "/", mustWork = FALSE)
  s = normalizePath(start, winslash = "/", mustWork = FALSE)

  if (p == s) return(".")

  s = sub("/*$", "/", s)

  if (startsWith(p, s)) {
    return(substr(p, nchar(s) + 1, nchar(p)))
  }
  return(p)
}

# shared batch directory conversion helper for Rmod2mod() and mod2Rmod()
batch_convert_files = function(indir, outdir = NULL, in_ext, out_ext, recursive = FALSE, verbose = TRUE, convert_fn) {

  indir = normalizePath(indir)

  outdir_null = is.null(outdir)

  if (!outdir_null) {
    outdir = normalizePath(outdir, mustWork = FALSE)
    outdir = gsub("(\\\\|/)$", "", outdir) # remove trailing slash
    if (verbose) cli::cli_alert_info("Output directory: {outdir}")
  }

  in_files = list.files(indir, pattern = paste0("\\.", in_ext, "$"), full.names = TRUE, recursive = recursive)

  if (length(in_files) == 0) {
    if (verbose) cli::cli_alert_warning("No .{in_ext} files found in directory: {indir}")
    return(invisible(NULL))
  }

  converted_files = character(length(in_files))

  for (i in seq_along(in_files)) {
    in_file = in_files[i]

    if (outdir_null) {
      file_outdir = dirname(in_file)
    } else if (recursive) {
      rel_path    = path_rel(dirname(in_file), start = indir)
      file_outdir = file.path(outdir, rel_path)
    } else {
      file_outdir = outdir
    }

    if (!dir.exists(file_outdir)) {
      dir.create(file_outdir, recursive = TRUE, showWarnings = FALSE)
      file_outdir = gsub("(\\\\|/)\\.$", "", file_outdir)
      if (verbose) cli::cli_alert_info("Created output directory: {file_outdir}")
    }

    rel_dir    = path_rel(dirname(in_file), start = indir)
    file_label = if (rel_dir == ".") { # nolint
      basename(in_file)
    } else {
      file.path(rel_dir, basename(in_file))
    }

    msg     = "Converting {i} of {length(in_files)}: {file_label}."
    err_msg = ""
    ok      = TRUE

    if (verbose) {
      cli::cli_progress_step(paste0("{cli::symbol$arrow_right} ", msg, ".."),
                             msg_done = paste0(msg, " Success!"),
                             msg_failed = paste0(msg, " Failed! {cli::pb_extra$err_msg}"),
                             extra      = list(err_msg = ""))
    }

    outfile_name = paste0(tools::file_path_sans_ext(basename(in_file)), ".", out_ext)
    outfile_path = file.path(file_outdir, outfile_name)

    converted_files[i] = tryCatch({
      convert_fn(in_file, file_outdir)
      outfile_path
    }, error = function(e) {
      ok <<- FALSE
      err_msg <<- conditionMessage(e)
      NA_character_
    })

    if (verbose) {
      cli::cli_progress_update(extra = list(err_msg = err_msg))
      cli::cli_progress_done(result = if (ok) "done" else "failed")
    }
  }

  successful_conversions = converted_files[!is.na(converted_files)]

  if (verbose) {
    message("\nConversion complete. ",
            length(successful_conversions), " of ",
            length(in_files), " files converted successfully.")
  }
  return(invisible(successful_conversions))
}

# compare dot separated version number (as string) with minimum version
compare_versions = function(version, minversion) {
  v1 = as.numeric(unlist(strsplit(version, "\\.")))
  v2 = as.numeric(unlist(strsplit(minversion, "\\.")))

  max_length = max(length(v1), length(v2))

  v1 = c(v1, rep(0, max_length - length(v1)))
  v2 = c(v2, rep(0, max_length - length(v2)))

  for (i in 1:max_length) {
    if (v1[i] > v2[i]) {
      return(TRUE)
    } else if (v1[i] < v2[i]) {
      return(FALSE)
    }
  }
  return(TRUE)
}

# computes the md5 hash
md5 = function(str) {
  digest::digest(str, algo = "md5", serialize = FALSE)
}

# computes an MD5 hash of a Deriv drule environment (used to invalidate cached derivatives if rules change)
hash_drule = function(drule = Deriv::drule) {
  nms = sortN(ls(envir = drule, all.names = TRUE))
  txt = paste(vapply(nms, function(nm) {
    nm %+% "=" %+% paste(deparse(drule[[nm]], width.cutoff = 500L), collapse = " ")
  }, character(1)), collapse = "\n")
  return(md5(txt))
}

# returns versioned cache filename using the first two digits of the Rmod version (major.minor)
cache_filename = function(ver = packageVersion("Rmod")) {
  return(paste0("cache_Deriv_", as.character(ver[1, 1:2]), ".rds"))
}

# returns outdated cache filenames in cache_path
old_cache_files = function(cache_path, current = cache_filename()) {
  if (!dir.exists(cache_path)) return(character(0))
  return(setdiff(list.files(cache_path, pattern = "^cache_Deriv.*\\.rds$"), current))
}

#' Clear the Rmod cache
#'
#' @description Delete the Rmod derivative cache directory or only outdated cache files from previous Rmod versions.
#'
#' @param old_only Only remove outdated cache files from previous Rmod versions, keeping the cache file of the current version? (default = `FALSE`)
#'
#' @details Computing the symbolic Jacobian of a model at compile time can be time consuming.
#' To improve compilation speed `Rmod` therefore by default caches computed derivatives for later use in `rappdirs::user_cache_dir(appname = "Rmod")`.
#' Cache files are named `cache_Deriv_<major>.<minor>.rds` according to the first two digits of the `Rmod` version,
#' so updating to a new minor or major version automatically creates a fresh cache file.
#' Caching can be deactivated by passing the appropriate argument in `compileRmod(..., use_cache = FALSE)` or globally by setting `options(Rmod_no_cache = TRUE)`.
#'
#'
#' `Rmod` caches the result of `Deriv::Deriv` for the triplet of an equation,
#' the argument with respect to which the derivative was taken and a hash of the alphabetically sorted user functions.
#' `Rmod` falls back to the cached result only if all three elements are unchanged,
#' which is determined using a joint MD5 hash using the `digest` package.
#' Caching is deactivated if `digest` is not installed or a `deriv_type` other than `"Deriv"` is used.
#'
#' @export
clear_cache = function(old_only = FALSE) {

  cache_path = rappdirs::user_cache_dir(appname = "Rmod")
  cache_path_norm = normalizePath(cache_path, winslash = "/", mustWork = FALSE) #nolint

  if (old_only) {
    old_files = old_cache_files(cache_path)
    n_old     = length(old_files) # nolint
    if (n_old == 0) {
      cli::cli_alert_info("No outdated cache files found in {cache_path_norm}.")
    } else {
      unlink(file.path(cache_path, old_files))
      cli::cli_alert_success("Successfully removed {n_old} outdated cache file{?s} from {cache_path_norm}.")
    }
    return(invisible(NULL))
  }

  unlink(cache_path, recursive = TRUE)
  cli::cli_alert_success("Successfully removed {cache_path_norm}. To deactivate caching globally use 'options(Rmod_no_cache = TRUE)'.")
  return(invisible(NULL))

}

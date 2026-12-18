# This is a tinytest helper file that is sourced in every test_*.R file

# About testing --------------------------------------

# There are 4 test suites:

# - Basic: only relies on packaged files
# - CRAN only: reduced version of Basic without Rmod model compilation (guarded by at_home())
# - Coverage: Basic + R_COVR set to "true", relies on local files (used when running covr::report())
# - Full: Basic + RMOD_TEST_FULL set to "true", relies on local files

# Recall to prefix all non-exported package function calls with Rmod:::!

if (!interactive()) pdf(NULL) # prevents plots from being saved to an Rplot.pdf

path_tmp  = gsub("\\\\", "/", tempdir())
path_tmp_custom = paste0(path_tmp, "_")
path_examples = file.path(system.file(package = "Rmod"), "examples")

# Helper functions ------------------------------------

# runs a script in a clean session, propagates error
run_in_clean_session = function(script_path, vanilla = FALSE) {
  exe_name = if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript"
  rscript_bin = file.path(R.home("bin"), exe_name)

  out = system2(
    command = rscript_bin,
    args =  c(if (vanilla) "--vanilla" else c("--no-save", "--no-restore"), shQuote(script_path)),
    stdout = TRUE,
    stderr = TRUE
  )
  
  if (!is.null(attr(out, "status"))) {
    stop("Background script failed:\n", paste(out, collapse = "\n"))
  }
}

# a wrapper function for testing writing an Rmod model to an R-script to a temporary
#  directory and running it from there
test_Rmod2script = function(Rmod_file, ...) {

  # create temporary dir that survives an R session restart
  dir.create(path_tmp_custom, showWarnings = FALSE)
  on.exit(expr = unlink(path_tmp_custom, recursive = TRUE)) # recreate temp path, cannot use tmpdir

  Rmodname = Rmod_file |> basename() |> tools::file_path_sans_ext()
  Rmod::compileRmod(Rmod_file, write = TRUE, writepath = file.path(path_tmp_custom, Rmodname), ...)

  run_in_clean_session(file.path(path_tmp_custom, Rmodname, "run.R"))
}
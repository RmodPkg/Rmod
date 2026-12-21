#' Precompile files for faster model compilation
#'
#' @description Precompile the `RcppEigen` header file and/or a static, model-independent C++ library with solution algorithms.
#'
#' @param clear Remove the precompiled files again. (default = `FALSE`)
#'
#' @details While running a model using C++ (`cpp = TRUE`) is significantly faster,
#' compilation of C++ code can be quite time-consuming. Precompiling non-model-specific
#' parts of the code can reduce the compilation time of a model.
#'
#' `precompile_header()` precompiles the `RcppEigen` header file and stores it
#' to the `Rmod` installation directory (`Rmod/precomplib/RcppEigenInclude.h.(gch|pch)`).
#' `Rmod` will automatically use the precompiled header file if it exists. This
#' decreases compile times at the cost of additional disk space (up to 400 MB).
#'
#' `precompile_staticlib()` will compile as many non-model-specific methods as
#' possible to a static C++ library that is stored in the
#' `Rmod` installation directory (`Rmod/precomplib/librmod.(lib|a)`). Once created,
#' it will be linked against whenever using `cpp = TRUE` and `standalone = FALSE`,
#' thereby reducing compile times. In this case, the model-specific data interface
#' is hidden using the 'pointer to implementation' paradigm, which allows more
#' methods to be compiled ahead of declaring model specific functions. This comes
#' with some additional overhead cost at run-time.
#'
#' `precompile()` is a wrapper function that runs both `precompile_header()` and
#' `precompile_staticlib()`.
#'
#' Re-installing `Rmod` automatically removes precompiled files and subsequently requires calling `precompile_xxx()` again.
#'
#' See the corresponding 'Compile-time and run-time performance' article for further tips to improve compile times (e.g. using `ccache`, activating parallel compilation in `make`).
#'
#' @name precompile
NULL


# returns build metadata used to detect outdated precompiled files
precomp_meta = function() {
  return(list(
    R         = paste0(R.version[["major"]], ".", R.version[["minor"]]),
    RcppEigen = as.character(packageVersion("RcppEigen")),
    Rcpp      = as.character(packageVersion("Rcpp")),
    Rmod      = as.character(packageVersion("Rmod")),
    CXX       = getMake("CXX")
  ))
}

# checks whether a precompiled file's saved metadata matches the current environment
precomp_is_current = function(metafile) {
  if (!file.exists(metafile)) return(FALSE)
  saved = tryCatch(readRDS(metafile), error = function(e) NULL)
  return(identical(saved, precomp_meta()))
}

#' @rdname precompile
#' @export
precompile = function(clear = FALSE) {

  precompile_header(clear)
  precompile_staticlib(clear)

}

#' @rdname precompile
#' @export
precompile_header = function(clear = FALSE) {


  check_rcpp_deps("Compiling to C++")

  loc = system.file("precomplib", package = "Rmod")

  if (clear) {
    unlink(file.path(loc, "RcppEigenInclude.h.gch")) # g++
    unlink(file.path(loc, "RcppEigenInclude.h.pch")) # clang++
    unlink(file.path(loc, "pch_meta.rds"))
    message("Precompiled header removed from ", loc, ". Run 'precompile_header()' to recreate.\n")
    return(invisible(NULL))
  }

  rmodtmpdir   = tempdir()
  unlink(file.path(rmodtmpdir, "*"))

  # copy generated cpp/h to rmodtmpdir
  file.copy(from = file.path(system.file("resources", package = "Rmod"), "RcppEigenInclude.h"), to = rmodtmpdir, overwrite = TRUE, copy.date = TRUE)

  # build Makefile
  R_INCLUDE         = paste0("-I", shQuote(Sys.getenv("R_INCLUDE_DIR")))
  RCPP_INCLUDE      = paste0("-I", shQuote(system.file("include", package = "Rcpp")))
  RCPPEIGEN_INCLUDE = paste0("-I", shQuote(system.file("include", package = "RcppEigen")))
  RCPPEIGEN_INCLUDE_HEADER = "RcppEigenInclude.h" # located in current directory

  CXX         = getMake("CXX")

  if (grepl("\\bg\\+\\+", CXX)) {
    PCH_EXT   = ".gch"
  } else if (grepl("\\bclang\\+\\+", CXX)) {
    PCH_EXT   = ".pch"
  } else {
    stoperr("dependencies", "Header precompilation requires either 'g++' or 'clang++'!\n")
  }

  CXXFLAGS    = getMake("CXXFLAGS")
  CPPFLAGS    = getMake("CPPFLAGS")
  CXXPICFLAGS = getMake("CXXPICFLAGS")
  OPENMP      = getMakevar("SHLIB_OPENMP_CXXFLAGS")
  WFLAGS      = getwflags()
  MAKE        = getMake("MAKE")
  NDEBUG      = "-DNDEBUG"

  Makefile_txt = c(paste0("CXX = ", CXX),
                   paste0("CXXFLAGS = ", CXXFLAGS),
                   paste0("CPPFLAGS = ", paste(CPPFLAGS, NDEBUG)),
                   paste0("CXXPICFLAGS = ", CXXPICFLAGS),
                   paste0("OPENMP = ", OPENMP),
                   paste0("WFLAGS = ", WFLAGS),
                   paste0("R_INCLUDE = ", R_INCLUDE),
                   paste0("RCPP_INCLUDE = ", RCPP_INCLUDE),
                   paste0("RCPPEIGEN_INCLUDE = ", RCPPEIGEN_INCLUDE),
                   paste0("RCPPEIGEN_INCLUDE_HEADER = ", RCPPEIGEN_INCLUDE_HEADER),
                   paste0("PCHHEADER = RcppEigenInclude.h"),
                   paste0("PCH_EXT = ", PCH_EXT)
  )

  Makefile_txt = c(Makefile_txt, "", Pkg_resources[["Makefile_pch"]])
  write2file(file.path(rmodtmpdir, "Makefile"), Makefile_txt, backup = FALSE, cpp = FALSE)

  cli::cli_h1("Precompiling RcppEigen header 'RcppEigenInclude.h{PCH_EXT}'")

  save_wd = getwd()
  on.exit({setwd(save_wd); unlink(rmodtmpdir)})
  setwd(rmodtmpdir)

  # run Makefile
  exit_make = system(MAKE, intern = FALSE) # returns 0 if success

  if (exit_make == 0) {
    cli::cli_alert_success("Header file successfully compiled!")
  } else {
    cli::cli_alert_danger("Compilation of header file failed!")
    return(invisible(NULL))
  }

  exit_copy = file.copy(from = file.path(rmodtmpdir, paste0("RcppEigenInclude.h", PCH_EXT)), to = loc, overwrite = TRUE) # returns TRUE if success

  if (exit_copy) {
    saveRDS(precomp_meta(), file.path(loc, "pch_meta.rds"))
    cli::cli_alert_success("Installed precompiled header file to Rmod installation. Use 'precompile_header(clear = TRUE)' to remove again.")
  } else {
    cli::cli_alert_danger("Installing precompiled header file to Rmod installation failed!")
    return(invisible(NULL))
  }

}

#' @rdname precompile
#' @export
precompile_staticlib = function(clear = FALSE) {

  check_rcpp_deps("Creating an Rcpp package")

  currentSys = Sys.info()["sysname"]
  STATICLIB_EXT = if (currentSys == "Windows") ".lib" else ".a"
  loc     = system.file("precomplib", package = "Rmod")
  lib_loc = file.path(loc, paste0("librmod", STATICLIB_EXT))

  if (clear) {
    unlink(lib_loc)
    unlink(file.path(loc, "librmod_meta.rds"))
    message("Static library removed from ", lib_loc, ". Run 'precompile_staticlib()' to recreate.\n")
    return(invisible(NULL))
  }

  rmodtmpdir   = tempdir()
  unlink(file.path(rmodtmpdir, "*"))

  # copy generated cpp/h to rmodtmpdir
  write2file(file.path(rmodtmpdir, "data.h"), Cpp_resources[["data_pimpl_h"]], backup = FALSE, cpp = TRUE)
  write2file(file.path(rmodtmpdir, "dynamic.cpp"), Cpp_resources[["dynamic_cpp"]], backup = FALSE, cpp = TRUE)
  write2file(file.path(rmodtmpdir, "dynamic.h"), Cpp_resources[["dynamic_h"]], backup = FALSE, cpp = TRUE)
  write2file(file.path(rmodtmpdir, "funcs.h"), c(Cpp_resources[["funcs_h_head_stat"]], Cpp_resources[["funcs_h_head_dyn"]]), backup = FALSE, cpp = TRUE)
  write2file(file.path(rmodtmpdir, "static.cpp"), Cpp_resources[["static_cpp"]], backup = FALSE, cpp = TRUE)
  write2file(file.path(rmodtmpdir, "static.h"), Cpp_resources[["static_h"]], backup = FALSE, cpp = TRUE)
  write2file(file.path(rmodtmpdir, "support.cpp"), Cpp_resources[["support_cpp"]], backup = FALSE, cpp = TRUE)
  write2file(file.path(rmodtmpdir, "support.h"), Cpp_resources[["support_h"]], backup = FALSE, cpp = TRUE)
  file.copy(from = file.path(system.file("resources", package = "Rmod"), "RcppEigenInclude.h"), to = rmodtmpdir, overwrite = TRUE, copy.date = TRUE)


  # build Makefile
  R_INCLUDE         = paste0("-I", shQuote(Sys.getenv("R_INCLUDE_DIR")))
  RCPP_INCLUDE      = paste0("-I", shQuote(system.file("include", package = "Rcpp")))
  RCPPEIGEN_INCLUDE = paste0("-I", shQuote(system.file("include", package = "RcppEigen")))
  RMOD_INCLUDE      = paste0("-I", shQuote(rmodtmpdir))

  CXX         = getMake("CXX")
  CXXFLAGS    = getMake("CXXFLAGS")
  CPPFLAGS    = getMake("CPPFLAGS")
  AR          = getMake("AR")
  ARFLAGS     = "rcs"
  CXXPICFLAGS = getMake("CXXPICFLAGS")
  OPENMP      = getMakevar("SHLIB_OPENMP_CXXFLAGS")
  WFLAGS      = getwflags()
  MAKE        = getMake("MAKE")
  NDEBUG      = "-DNDEBUG"

  Makefile_txt = c(paste0("STATICLIB_EXT = ", STATICLIB_EXT),
                   paste0("AR = ", AR),
                   paste0("ARFLAGS = ", ARFLAGS),
                   paste0("CXX = ", CXX),
                   paste0("CXXFLAGS = ", CXXFLAGS),
                   paste0("CPPFLAGS = ", paste(CPPFLAGS, NDEBUG)),
                   paste0("CXXPICFLAGS = ", CXXPICFLAGS),
                   paste0("OPENMP = ", OPENMP),
                   paste0("WFLAGS = ", WFLAGS),
                   paste0("R_INCLUDE = ", R_INCLUDE),
                   paste0("RCPP_INCLUDE = ", RCPP_INCLUDE),
                   paste0("RCPPEIGEN_INCLUDE = ", RCPPEIGEN_INCLUDE),
                   paste0("RMOD_INCLUDE = ", RMOD_INCLUDE),
                   paste0("PCH_INCLUDE = ", pchavailable())
  )

  Makefile_txt = c(Makefile_txt, "", Pkg_resources[["Makefile_tail"]])
  write2file(file.path(rmodtmpdir, "Makefile"), Makefile_txt, backup = FALSE, cpp = FALSE)

  cli::cli_h1("Precompiling static C++ library 'librmod{STATICLIB_EXT}'")

  save_wd = getwd()
  on.exit({setwd(save_wd); unlink(rmodtmpdir)})
  setwd(rmodtmpdir)

  # run Makefile
  exit_make = system(MAKE, intern = FALSE) # returns 0 if success

  if (exit_make == 0) {
    cli::cli_alert_success("Static library successfully compiled!")
  } else {
    cli::cli_alert_danger("Compilation of static library failed!")
    return(invisible(NULL))
  }

  exit_copy = file.copy(from = file.path(rmodtmpdir, paste0("librmod", STATICLIB_EXT)), to = loc, overwrite = TRUE) # returns TRUE if success

  if (exit_copy) {
    saveRDS(precomp_meta(), file.path(loc, "librmod_meta.rds"))
    cli::cli_alert_success("Installed static library to Rmod installation. Use 'precompile_staticlib(clear = TRUE)' to remove again.")
  } else {
    cli::cli_alert_danger("Installing compiled static library to Rmod installation failed!")
    return(invisible(NULL))
  }
}


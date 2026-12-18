# This is a tinytest helper file that is sourced in every test_*.R file
# sets local paths for full test suite

if ((Sys.getenv("RMOD_TEST_FULL") == "true") || (Sys.getenv("R_COVR") == "true")) {
  path_test = normalizePath("~/Rmods") # local test files
  path_test_errors = normalizePath("~/Rmods/_TEST_ERROR") # local error test files
  path_test_dynare = normalizePath("~/Dynare") # local Dynare mod files
}
# Test: This test file should only run by covr (manually: covr::report())
# Continuation of test_covr_02.R starting with clean slate

if (Sys.getenv("R_COVR") == "true") {

source("helper.R", local = TRUE)
source("helper_full.R", local = TRUE)

# Coverage tests ------------------------------
# build C++ package (without installing or running)
cur_path = getwd()
unlink(file.path(path_tmp, "rbchabitcpp"), recursive = TRUE)
expect_silent(compileRmod(file.path(path_test, "rbc_habit.Rmod"), write = TRUE, writepath = path_tmp, cpp = TRUE, noinstall = TRUE))
setwd(cur_path)
unlink(file.path(path_tmp, "rbchabitcpp"), recursive = TRUE) # clean up again

# precompile header (careful: this will change precompilation for installed Rmod package!, should not be part of regular test suite)
expect_silent(precompile())
expect_silent(precompile(clear = TRUE))

}
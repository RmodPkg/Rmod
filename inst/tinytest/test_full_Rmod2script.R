# Test: Models compile to scripts in temporary directory without error and run successfully

# Coverage/Full tests ------------------------------
if ((Sys.getenv("RMOD_TEST_FULL") == "true") || (Sys.getenv("R_COVR") == "true")) {

source("helper.R", local = TRUE)
source("helper_full.R", local = TRUE)

# expect_silent(test_Rmod2script(file.path(path_test, "Hansen1985_lab_test.Rmod"), standalone = TRUE))
expect_silent(test_Rmod2script(file.path(path_test, "k_inv3_unroll.Rmod")))
expect_silent(test_Rmod2script(file.path(path_test, "rbc_calib.Rmod")))
expect_silent(test_Rmod2script(file.path(path_test, "NK_Taylor_short_def.Rmod")))
expect_silent(test_Rmod2script(file.path(path_test, "NK_Taylor_short_def.Rmod"), deriv_type = "AD"))

}

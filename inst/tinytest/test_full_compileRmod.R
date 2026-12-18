# Test: Compile and run example models successfully
# Put the C++ tests first (because of tmp directory pollution)

# Full tests ------------------------------
if (Sys.getenv("RMOD_TEST_FULL") == "true") {

source("helper.R", local = TRUE)
source("helper_full.R", local = TRUE)

# C++ compilation
expect_silent(compileRmod(file.path(path_examples, "k_inv_multidim.Rmod"), cpp = TRUE))
expect_silent(compileRmod(file.path(path_examples, "k_inv_multidim.Rmod"), cpp = TRUE, deriv_type = "AD"))
expect_silent(compileRmod(file.path(path_examples, "rbc_pp_def_if.Rmod"), cpp = TRUE))
expect_silent(compileRmod(file.path(path_test, "k_inv_lagged.Rmod"), cpp = TRUE))
expect_silent(compileRmod(file.path(path_test, "k_inv_lagged2.Rmod"), cpp = TRUE))

# Models compile and run without error from local directory
expect_silent(compileRmod(file.path(path_test, "Hansen1985_lab_test.Rmod"))) # careful: CRAN allows only 2 threads at most // reduced shock period to save time

expect_silent(compileRmod(file.path(path_test, "k_inv.Rmod")))
expect_silent(compileRmod(file.path(path_test, "k_inv_index.Rmod")))
expect_silent(compileRmod(file.path(path_test, "k_inv_nostate.Rmod")))
expect_silent(compileRmod(file.path(path_test, "k_inv3_unroll.Rmod")))
expect_silent(compileRmod(file.path(path_test, "k_inv_lagged.Rmod")))
expect_silent(compileRmod(file.path(path_test, "k_inv_lagged2.Rmod")))
expect_silent(compileRmod(file.path(path_test, "k_inv_lagged4.Rmod")))
expect_silent(compileRmod(file.path(path_test, "k_inv_bound.Rmod")))
expect_silent(compileRmod(file.path(path_test, "k_inv_multidim_bound.Rmod")))
expect_silent(compileRmod(file.path(path_test, "k_inv_lagged4_aux.Rmod")))
expect_silent(compileRmod(file.path(path_test, "k_inv3_unroll_lead_lag.Rmod")))
expect_silent(compileRmod(file.path(path_test, "preproc_test_multidim.Rmod")))
expect_silent(compileRmod(file.path(path_test, "preproc_test_multidim_defaults.Rmod")))
expect_silent(compileRmod(file.path(path_test, "rbc_exolab.Rmod")))
expect_silent(compileRmod(file.path(path_test, "rbc_habit2.Rmod")))
expect_silent(compileRmod(file.path(path_test, "rbc_nostate.Rmod")))
expect_silent(compileRmod(file.path(path_test, "rbc_pp.Rmod")))
expect_silent(compileRmod(file.path(path_test, "rbc_calib.Rmod")))
expect_silent(compileRmod(file.path(path_test, "rbc_shocks2.Rmod")))
expect_silent(compileRmod(file.path(path_test, "RBC_qTob.Rmod")))
expect_silent(compileRmod(file.path(path_test, "NK_Taylor_short.Rmod")))
expect_silent(compileRmod(file.path(path_test, "NK_Taylor_short_def.Rmod")))

expect_silent(compileRmod(file.path(path_test, "NK_Taylor_short_def.Rmod"), deriv_type = "AD"))
expect_silent(compileRmod(file.path(path_examples, "k_inv_multidim.Rmod"), deriv_type = "AD"))
expect_silent(compileRmod(file.path(path_examples, "k_inv_multidim.Rmod"), deriv_type_calib = "Deriv"))

expect_silent(compileRmod(file.path(path_examples, "rbc.Rmod"), calib_elim_explicit = TRUE))
expect_silent(compileRmod(file.path(path_examples, "DMP_simple.Rmod"), calib_elim_explicit = TRUE))
expect_silent(compileRmod(file.path(path_examples, "rbc_pp_def_if.Rmod"), calib_elim_explicit = TRUE))

expect_silent(compileRmod(file.path(path_test, "NK_Taylor_short_def.Rmod"), calib_elim_explicit = TRUE))
expect_silent(compileRmod(file.path(path_test, "RBC_qTob.Rmod"), calib_elim_explicit = TRUE))

}
# Test: Models compile to scripts in temporary directory without error and run successfully

source("helper.R", local = TRUE)

# CRAN-only tests ---------------------

expect_silent(test_Rmod2script(file.path(path_examples, "rbc_habit.Rmod")))

if (!at_home()) exit_file("Skipping long-running tests on CRAN")

# Basic tests --------------------------------------
expect_silent(test_Rmod2script(file.path(path_examples, "Hicks_demand_2goods.Rmod"), standalone = TRUE))
expect_silent(test_Rmod2script(file.path(path_examples, "DMP_simple.Rmod")))
expect_silent(test_Rmod2script(file.path(path_examples, "k_inv_multidim.Rmod")))
expect_silent(test_Rmod2script(file.path(path_examples, "rbc_pp_def_if.Rmod"), standalone = TRUE))
expect_silent(test_Rmod2script(file.path(path_examples, "portfolio_problem_v4.Rmod")))
expect_silent(test_Rmod2script(file.path(path_examples, "Hansen1985_lab.Rmod")))
expect_silent(test_Rmod2script(file.path(path_examples, "Hansen1985_lab.Rmod"), standalone = TRUE))
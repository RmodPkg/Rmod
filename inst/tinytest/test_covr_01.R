# Test: This test file should only run by covr (manually: covr::report())

if (Sys.getenv("R_COVR") == "true") {

source("helper.R", local = TRUE)
source("helper_full.R", local = TRUE)

# Coverage tests ------------------------------
# just compiling
expect_silent(compileRmod(file.path(path_test, "Hansen1985_lab_test.Rmod"), run = FALSE))
expect_silent(compileRmod(file.path(path_test, "_IMPORT_EXPORT", "FISK_NK1.Rmod"), run = FALSE))
expect_silent(compileRmod(file.path(path_test, "k_inv3_unroll.Rmod"), run = FALSE))
expect_silent(compileRmod(file.path(path_examples, "rbc_habit.Rmod"), deriv_type = "AD"))
expect_silent(compileRmod(file.path(path_examples, "rbc_habit.Rmod"), deriv_type_calib = "Deriv"))

expect_silent(compileRmod(file.path(path_examples, "rbc_habit.Rmod"), cpp = TRUE, deriv_type = "AD", run = FALSE))
expect_silent(compileRmod(file.path(path_examples, "blanchard_closed.Rmod"), cpp = TRUE, run = FALSE))
expect_silent(compileRmod(file.path(path_examples, "rbc_habit.Rmod"), deriv_type = "AD"))
expect_silent(compileRmod(file.path(path_examples, "rbc_habit.Rmod"), write = TRUE, writepath = path_tmp))
expect_silent(compileRmod(file.path(path_examples, "rbc_habit.Rmod"), write = TRUE, writepath = path_tmp, standalone = TRUE))

expect_silent(compileRmod(file.path(path_test, "rbc_calib.Rmod"), run = FALSE))
expect_silent(compileRmod(file.path(path_examples, "energy_production.Rmod"), run = FALSE))

# preprocess
expect_silent(preprocRmod(file.path(path_examples, "rbc_pp_def_if.Rmod")))

# running
expect_silent({myRmod = compileRmod(file.path(path_examples, "portfolio_problem_v2.Rmod")); print(myRmod); summary(myRmod); print(summary(myRmod)); foo = as.list(myRmod); plot(myRmod)})
# expect_silent(compileRmod(file.path(path_examples, "rbc_habit.Rmod"), cpp = TRUE)) cannot have the same model compiled to C++ within a test file
expect_silent(compileRmod(file.path(path_test, "Hansen1985_lab_test.Rmod")))
expect_silent(compileRmod(file.path(path_test, "Hansen1985_lab_test_nworker1.Rmod")))
expect_silent(compileRmod(file.path(path_test, "_IMPORT_EXPORT", "FISK_NK1.Rmod")))
expect_silent(compileRmod(file.path(path_test, "rbc_part1.Rmod"))) # includes rbc_part2.Rmod
expect_silent(compileRmod(file.path(path_examples, "rbc_ssj.Rmod"), calib_elim_explicit = TRUE))

# import/export
expect_false(any(is.na(Rmod2mod(indir = file.path(path_test, "_IMPORT_EXPORT"), outdir = path_tmp, overwrite = TRUE))))
expect_false(any(is.na(mod2Rmod(indir = path_test_dynare, outdir = path_tmp, overwrite = TRUE))))

}
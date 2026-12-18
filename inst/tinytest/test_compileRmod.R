# Test: Compile and run example models successfully

source("helper.R", local = TRUE)

# CRAN-only tests --------------------------

expect_silent(compileRmod(file.path(path_examples, "rbc_habit.Rmod")))

if (!at_home() && Sys.getenv("R_COVR") != "true") exit_file("Skipping long-running tests on CRAN!")

# Basic tests ------------------------------

# all example models
rmod_files = list.files(path_examples, pattern = "\\.Rmod$", full.names = TRUE)

for (rmod_file in rmod_files) expect_silent(compileRmod(rmod_file))

# example model with C++ compilation (at least one example in Basic test)
expect_silent(compileRmod(file.path(path_examples, "rbc_habit.Rmod"), cpp = TRUE))

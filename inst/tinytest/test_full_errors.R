# Test: Rmod error handling

# Coverage/Full tests ------------------------------
if ((Sys.getenv("RMOD_TEST_FULL") == "true") || (Sys.getenv("R_COVR") == "true")) {

source("helper.R", local = TRUE)
source("helper_full.R", local = TRUE)

expect_error(compileRmod(file.path(path_test_errors, "error_syntax_001.Rmod")), class = "syntax_error") # missing closing bracket
expect_error(compileRmod(file.path(path_test_errors, "error_syntax_002.Rmod")), class = "syntax_error") # wrong operator chain +^ in model block
expect_error(compileRmod(file.path(path_test_errors, "error_syntax_003.Rmod")), class = "syntax_error") # missing operator +
expect_error(compileRmod(file.path(path_test_errors, "error_syntax_004.Rmod")), class = "syntax_error") # invalid characters %% & :
expect_error(compileRmod(file.path(path_test_errors, "error_syntax_005.Rmod")), class = "syntax_error") # unexpected symbol (missing operator)

# no 6 currently

expect_error(compileRmod(file.path(path_test_errors, "error_syntax_007.Rmod")), class = "syntax_error") # invalid variable names
expect_error(compileRmod(file.path(path_test_errors, "error_syntax_008.Rmod")), class = "syntax_error") # missing closing brackets [IMPROVE]
expect_error(compileRmod(file.path(path_test_errors, "error_syntax_009.Rmod")), class = "syntax_error") # old {}-syntax
expect_error(compileRmod(file.path(path_test_errors, "error_syntax_010.Rmod")), class = "syntax_error") # undefined user functions

# no 11, 12, 13 currently

expect_error(compileRmod(file.path(path_test_errors, "error_syntax_014.Rmod")), class = "syntax_error") # wrong operator chain +^ in calib block
expect_error(compileRmod(file.path(path_test_errors, "error_syntax_015.Rmod")), class = "syntax_error") # undefined user functions with named arguments

# no 16 currently

expect_error(compileRmod(file.path(path_test_errors, "error_syntax_017.Rmod")), class = "syntax_error") # missing operator between [] and () => do not allow subsettable functions
expect_error(compileRmod(file.path(path_test_errors, "error_syntax_018.Rmod")), class = "syntax_error") # unexpected numeric constant
expect_error(compileRmod(file.path(path_test_errors, "error_syntax_019.Rmod")), class = "syntax_error") # undefined and non-subsettable user functions

expect_error(compileRmod(file.path(path_test_errors, "error_grammar_001.Rmod")), class = "grammar_error") # missing declaration
expect_error(compileRmod(file.path(path_test_errors, "error_grammar_002.Rmod")), class = "grammar_error") # wrong model block name
expect_error(compileRmod(file.path(path_test_errors, "error_grammar_003.Rmod")), class = "grammar_error") # wrong calib block name
expect_error(compileRmod(file.path(path_test_errors, "error_grammar_004.Rmod")), class = "grammar_error") # wrong expression line break in calib
expect_error(compileRmod(file.path(path_test_errors, "error_grammar_005.Rmod")), class = "grammar_error") # invalid index names (only small letters rule)
expect_error(compileRmod(file.path(path_test_errors, "error_grammar_006.Rmod")), class = "grammar_error") # additional = in calib block
expect_error(compileRmod(file.path(path_test_errors, "error_grammar_007.Rmod")), class = "grammar_error") # additional = in model block
expect_error(compileRmod(file.path(path_test_errors, "error_grammar_008.Rmod")), class = "grammar_error") # missing = in model block
expect_error(compileRmod(file.path(path_test_errors, "error_grammar_009.Rmod")), class = "grammar_error") # additional =, missing = in model block
expect_error(compileRmod(file.path(path_test_errors, "error_grammar_010.Rmod")), class = "grammar_error") # undefined user function, missing = has precedence
expect_error(compileRmod(file.path(path_test_errors, "error_grammar_011.Rmod")), class = "grammar_error") # invalid declaration keyword
expect_error(compileRmod(file.path(path_test_errors, "error_grammar_012.Rmod")), class = "grammar_error") # used log as variable

expect_error(compileRmod(file.path(path_test_errors, "error_logic_001.Rmod")), class = "logic_error") # parameter not declared
expect_error(compileRmod(file.path(path_test_errors, "error_logic_002.Rmod")), class = "logic_error") # parameter and exogenous variable not declared [IMPROVE]
expect_error(compileRmod(file.path(path_test_errors, "error_logic_003.Rmod")), class = "logic_error") # undefined indices (caught before invalid indices)
expect_error(compileRmod(file.path(path_test_errors, "error_logic_004.Rmod")), class = "logic_error") # variable without [tt]
expect_error(compileRmod(file.path(path_test_errors, "error_logic_005.Rmod")), class = "logic_error") # time-indexed name without 0 suffix in calib

expect_error(compileRmod(file.path(path_test_errors, "error_preproc_001.Rmod")), class = "preproc_error") # missing = in preproc block
expect_error(compileRmod(file.path(path_test_errors, "error_preproc_002.Rmod")), class = "preproc_error") # missing @ and = in preproc block [WRONGLY MARKED]

}
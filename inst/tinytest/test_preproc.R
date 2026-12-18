# Test: Rmod pre-processor

# CRAN-only tests ---------------------

txt =  c(
  "@FOR (@s = A, B, C)",
  "  Cons@s: Cons@s[tt+1] = betta*(1 + r[tt]) * Cons@s[tt]",
  "@ENDFOR",
  "",
  "@FOR (@s = 1:4)",
  "  Cons@s: Cons@s[tt+1] = betta*(1 + r[tt]) * Cons@s[tt]",
  "@ENDFOR",
  "",
  "@IF (myoption == 1)",
  "  Cons: Cons[tt] = X1[tt]",
  "@ELSEIF(myoption == 2)  # no space",
  "  Cons: Cons[tt] = X2[tt]",
  "@ELSE",
  "  Cons: Cons[tt] = X3[tt]",
  "@ENDIF"
)

tmp_env = new.env()
tmp_env[["myoption"]] = 2

# convert to operators
expect_silent(Rmod:::preproc_if(txt, "test_block", tmp_env))
expect_silent(Rmod:::preproc_for(txt, "test_block"))

# @FOR handles chained loop controls with 2 variables

txt = c(
"@FOR(@s = A, B | @w = x, y)",
"  X@s@w: value = @s_@w",
"@ENDFOR"
)

result = Rmod:::preproc_for(txt, "test_block")

# should create 2 × 2 = 4 statements
expect_length(result, 4)

# check all combinations are present
expect_true(any(grepl("XAx.*A_x", result)))
expect_true(any(grepl("XAy.*A_y", result)))
expect_true(any(grepl("XBx.*B_x", result)))
expect_true(any(grepl("XBy.*B_y", result)))

# @FOR handles chained loop controls with 3 variables

txt = c(
"@FOR(@i = 1, 2 | @j = A, B | @k = x, y, z)",
"  eq@j@i@k: var = @j@i@k",
"@ENDFOR"
)

result = Rmod:::preproc_for(txt, "test_block")

# should create 2 × 2 × 3 = 12 statements
expect_length(result, 12)

# spot check a few combinations
expect_true(any(grepl("eqA1x", result)))
expect_true(any(grepl("eqB2z", result)))
expect_true(any(grepl("A1x", result)))
expect_true(any(grepl("B2z", result)))

# @FOR handles different list lengths

txt = c(
"@FOR(@s = A, B, C, D | @w = x, y)",
"  X@s@w: value",
"@ENDFOR"
)

result = Rmod:::preproc_for(txt, "test_block")

# should create 4 × 2 = 8 statements
expect_length(result, 8)

# @FOR single variable still works (backward compatibility)

txt = c(
"@FOR(@s = A, B, C)",
"  Cons@s: Cons@s[tt];",
"@ENDFOR"
)

result = Rmod:::preproc_for(txt, "test_block")

# should create 3 statements
expect_length(result, 3)
expect_true(any(grepl("ConsA", result)))
expect_true(any(grepl("ConsB", result)))
expect_true(any(grepl("ConsC", result)))

# @FOR errors on duplicate pattern names

txt = c(
"@FOR(@s = A, B | @s = C, D)",
"  statement",
"@ENDFOR"
)

expect_error(Rmod:::preproc_for(txt, "test_block"), class = "preproc_error")

# @FOR errors on invalid pattern format

txt = c(
"@FOR(@s = A, B | W = C, D)",  # missing @ on second pattern
"  statement;",
"@ENDFOR"
)

expect_error(Rmod:::preproc_for(txt, "test_block"), class = "preproc_error")

# @FOR errors when exceeding max chain variables

# create a @FOR with 11 variables (exceeds MAX_CHAIN_VARS = 10)
patterns = paste0("@v", 1:11, " = A, B", collapse = " | ")
txt = c(
paste0("@FOR(", patterns, ")"),
"  statement",
"@ENDFOR"
)

expect_error(Rmod:::preproc_for(txt, "test_block"), class = "preproc_error")

# @FOR handles whitespace correctly

txt = c(
"@FOR ( @s = A , B , C| @w = x , y )",  # different spaces
"  X@s@w: value",
"@ENDFOR"
)

result = Rmod:::preproc_for(txt, "test_block")

# should still create 3 × 2 = 6 statements
expect_length(result, 6)

# @FOR with chained variables creates cartesian product even without pattern matches

txt = c(
"@FOR(@s = A, B | @w = x, y)",
"  NoPattern: value = 123",  # no @s or @w in this line
"@ENDFOR"
)

result = Rmod:::preproc_for(txt, "test_block")

# should still create 4 statements (cartesian product applied regardless)
expect_length(result, 4)
# all should be identical since no patterns to replace
expect_true(all(grepl("NoPattern: value = 123", result)))

# @FOR handles simple nested loops

txt = c(
"@FOR(@i = a, b)",
"  @FOR(@j = A, B)",
"    X@i@j: X@i@j = @i@j;",
"  @ENDFOR",
"  X@i: X@i = @i",
"@ENDFOR"
)

result = Rmod:::preproc_for(txt, "test_block")

# should create 2 × 2 + 2 = 6 statements
expect_length(result, 6)

# check all combinations are present
expect_true(any(grepl("XaA.*aA", result)))
expect_true(any(grepl("XaB.*aB", result)))
expect_true(any(grepl("XbA.*bA", result)))
expect_true(any(grepl("XbB.*bB", result)))
expect_true(any(grepl("Xa.*a", result)))
expect_true(any(grepl("Xb.*b", result)))

# @FOR handles deeply nested loops

txt = c(
"@FOR(@i = 1, 2)",
"  @FOR(@j = A, B)",
"    @FOR(@k = x, y)",
"      X@i@j@k: X@i@j@k = 1",
"    @ENDFOR",
"  @ENDFOR",
"@ENDFOR"
)

result = Rmod:::preproc_for(txt, "test_block")

# should create 2 × 2 × 2 = 8 statements
expect_length(result, 8)

# spot checks
expect_true(any(grepl("X1Ax", result)))
expect_true(any(grepl("X2By", result)))
expect_true(any(grepl("X1Bx", result)))
expect_true(any(grepl("X2Ay", result)))

# @FOR nested loops with chained variables

txt = c(
"@FOR(@i = 1, 2 | @j = A, B)",
"  @FOR(@k = x, y)",
"    X@i@j@k: X@i@j@k = 1.0",
"  @ENDFOR",
"@ENDFOR"
)

result = Rmod:::preproc_for(txt, "test_block")

# should create (2 × 2) × 2 = 8 statements
expect_length(result, 8)

# spot checks
expect_true(any(grepl("X1Ax", result)))
expect_true(any(grepl("X2By", result)))

# @FOR nested with chained in both levels

txt = c(
"@FOR(@i = 1, 2 | @j = A, B)",
"  @FOR(@k = x, y | @m = p, q)",
"    X@i@j@k@m: X@i@j@k@m = 1.0",
"  @ENDFOR",
"@ENDFOR"
)

result = Rmod:::preproc_for(txt, "test_block")

# should create (2 × 2) × (2 × 2) = 16 statements
expect_length(result, 16)

# @FOR handles empty nested loop body

txt = c(
"@FOR(@i = 1, 2)",
"  @FOR(@j = A, B)",
"  @ENDFOR",
"@ENDFOR"
)

result = Rmod:::preproc_for(txt, "test_block")

# empty loop should produce no output
expect_length(result, 0)

# @FOR nested loops with multiple statements per level

txt = c(
"@FOR(@i = 1, 2)",
"  stmt_outer@i: outer",
"  @FOR(@j = A, B)",
"    stmt_inner@i@j: inner",
"  @ENDFOR",
"  stmt_outer2@i: outer2",
"@ENDFOR"
)

result = Rmod:::preproc_for(txt, "test_block")

# should create 2 * (1 + 2 + 1) = 8 statements
expect_length(result, 8)

# check structure
expect_true(any(grepl("stmt_outer1", result)))
expect_true(any(grepl("stmt_inner1A", result)))
expect_true(any(grepl("stmt_inner1B", result)))
expect_true(any(grepl("stmt_outer21", result)))

# @FOR errors on pattern name collision in nested loops

txt = c(
"@FOR(@i = 1, 2)",
"  @FOR(@i = A, B)",  # reusing @i from outer loop
"    statement",
"  @ENDFOR",
"@ENDFOR"
)

expect_error(Rmod:::preproc_for(txt, "test_block"), class = "preproc_error")

# @FOR errors on mismatched ENDFOR count

txt = c(
"@FOR(@i = 1, 2)",
"  @FOR(@j = A, B)",
"    statement",
"@ENDFOR"  # missing one @ENDFOR
)

expect_error(Rmod:::preproc_for(txt, "test_block"), class = "preproc_error")

# @FOR errors on orphaned ENDFOR"

txt = c(
"@ENDFOR"  # no matching @FOR
)

expect_error(Rmod:::preproc_for(txt, "test_block"), class = "preproc_error")

# +++++ Tests for preproc_sugar with chained loops +++++

# preproc_sugar handles chained loops with 2 variables
txt = c("Cons@j@i: Cons@j@i[tt] = 10 | @j = A, B | @i = x, y")

result = Rmod:::preproc_sugar(txt)

expect_length(result, 3)  # @FOR line, content line, @ENDFOR line
expect_true(any(grepl("@FOR\\(@j = A, B \\| @i = x, y\\)", result)))
expect_true(any(grepl("Cons@j@i: Cons@j@i\\[tt\\] = 10", result)))
expect_true(any(grepl("@ENDFOR", result)))

# preproc_sugar handles chained loops with 3 variables"
txt = c("X@i@j@k: value = 1 | @i = 1, 2 | @j = A, B | @k = x, y")

result = Rmod:::preproc_sugar(txt)

expect_true(any(grepl("@FOR\\(@i = 1, 2 \\| @j = A, B \\| @k = x, y\\)", result)))
expect_true(any(grepl("X@i@j@k: value = 1", result)))
expect_true(any(grepl("@ENDFOR", result)))

# preproc_sugar preserves non-macro pipe segments"
txt = c("X@j@k: X@j@k[i,tt] = 10 | @j = A, B | i = 1:5 | @k = x, y")

result = Rmod:::preproc_sugar(txt)

# Should extract @j and @k to @FOR
expect_true(any(grepl("@FOR\\(@j = A, B \\| @k = x, y\\)", result)))
# Should keep i = 1:5 in the body line
expect_true(any(grepl("X@j@k: X@j@k\\[i,tt\\] = 10 \\| i = 1:5", result)))
expect_true(any(grepl("@ENDFOR", result)))

# preproc_sugar preserves non-macro segments in mixed order
txt = c("X@j@k: X@j@k[i,tt] = 10 | @j = A, B | i = 1:5 | @k = x, y | m = 3:7")

result = Rmod:::preproc_sugar(txt)

# Macro controls go to @FOR
expect_true(any(grepl("@FOR\\(@j = A, B \\| @k = x, y\\)", result)))
# Non-macro segments stay in body (order preserved)
expect_true(any(grepl("i = 1:5 \\| m = 3:7", result)))

# preproc_sugar preserves comments
txt = c("Cons@j: Cons@j[tt] = 10 | @j = A, B # my comment")

result = Rmod:::preproc_sugar(txt)

expect_true(any(grepl("# my comment", result)))
expect_true(any(grepl("@FOR\\(@j = A, B\\)", result)))

# preproc_sugar backward compatible with single loop
txt = c("Cons@j: Cons@j[tt] = 10 | @j = A, B")

result = Rmod:::preproc_sugar(txt)

expect_true(any(grepl("@FOR\\(@j = A, B\\)", result)))
expect_true(any(grepl("Cons@j: Cons@j\\[tt\\] = 10", result)))
expect_true(any(grepl("@ENDFOR", result)))

# preproc_sugar ignores lines without declaration colon
txt = c("some_expr | @j = A, B")

result = Rmod:::preproc_sugar(txt)

# Should remain unchanged (no colon declaration pattern)
expect_identical(result, txt)

# preproc_sugar ignores explicit @FOR statements
txt = c("@FOR(@j = A, B | @i = x, y)",
        "  body",
        "@ENDFOR")

result = Rmod:::preproc_sugar(txt)

# Should remain unchanged
expect_identical(result, txt)

# preproc_sugar handles whitespace variations
txt = c("X@j:  value |  @j = A, B  |  @i = x, y  ")

result = Rmod:::preproc_sugar(txt)

# Should handle extra whitespace gracefully
expect_true(any(grepl("@FOR\\(@j = A, B \\| @i = x, y\\)", result)))

# preproc_sugar handles empty non-macro segments gracefully
txt = c("X@j: value | @j = A, B | | @k = x, y")

result = Rmod:::preproc_sugar(txt)

# Should handle empty segments (between ||)
expect_true(any(grepl("@FOR\\(@j = A, B \\| @k = x, y\\)", result)))
# Should not have dangling pipes in the body
body_line = result[grepl("X@j: value", result)]
expect_false(grepl("\\|\\s*$", body_line))  # No trailing pipe

# preproc_sugar + preproc_for full integration with chained loops"
txt = c("Cons@j@i: Cons@j@i[tt] = 10 | @j = A, B | @i = x, y")

# Run through full pipeline
result = txt |>
Rmod:::preproc_sugar() |>
Rmod:::preproc_for(keyword = "test_block")

# Should expand to 2 × 2 = 4 statements
expect_length(result, 4)

# Verify all combinations present
expect_true(any(grepl("ConsAx", result)))
expect_true(any(grepl("ConsAy", result)))
expect_true(any(grepl("ConsBx", result)))
expect_true(any(grepl("ConsBy", result)))

# preproc_sugar + preproc_for preserves non-macro segments"
txt = c("X@j@k: X@j@k[i,tt] = 10 | @j = A, B | i = 1:5 | @k = x, y")

result = txt |>
Rmod:::preproc_sugar() |>
Rmod:::preproc_for(keyword = "test_block")

# Should expand to 2 × 2 = 4 statements
expect_length(result, 4)

# All expanded statements should preserve "i = 1:5"
expect_true(all(grepl("i = 1:5", result)))

# +++++ Tests for @FOR with integer range syntax +++++

# @FOR expands simple ascending range
txt = c(
"@FOR(@i = 1:3)",
"  X@i: X@i[tt] = 1.0",
"@ENDFOR"
)

result = Rmod:::preproc_for(txt, "test_block")

# Should expand to 3 statements
expect_length(result, 3)
expect_true(any(grepl("X1", result)))
expect_true(any(grepl("X2", result)))
expect_true(any(grepl("X3", result)))

# @FOR expands descending range
txt = c(
"@FOR(@i = 5:1)",
"  X@i: X@i[tt] = 1.0",
"@ENDFOR"
)

result = Rmod:::preproc_for(txt, "test_block")

# Should expand to 5, 4, 3, 2, 1
expect_length(result, 5)
expect_true(any(grepl("X5", result)))
expect_true(any(grepl("X4", result)))
expect_true(any(grepl("X1", result)))

# Check order: first should be X5, last should be X1
expect_match(result[1], "X5")
expect_match(result[5], "X1")

# @FOR expands range with whitespace
txt = c(
"@FOR(@i = 1 : 5 )",
"  X@i: X@i[tt] = 1.0",
"@ENDFOR"
)

result = Rmod:::preproc_for(txt, "test_block")

expect_length(result, 5)

# @FOR handles mixed range and explicit values
txt = c(
"@FOR(@i = 1:3, 5, 7:9)",
"  X@i: X@i[tt] = 1.0",
"@ENDFOR"
)

result = Rmod:::preproc_for(txt, "test_block")

# Should expand to: 1, 2, 3, 5, 7, 8, 9 = 7 statements
expect_length(result, 7)
expect_true(any(grepl("X1", result)))
expect_true(any(grepl("X3", result)))
expect_true(any(grepl("X5", result)))
expect_true(any(grepl("X7", result)))
expect_true(any(grepl("X9", result)))

# X4 and X6 should NOT exist
expect_false(any(grepl("X4", result)))
expect_false(any(grepl("X6", result)))

# @FOR handles chained loops with ranges"
txt = c(
"@FOR(@i = 1:2 | @j = 5:7)",
"  X@i@j: X@i@j[tt] = 1.0",
"@ENDFOR"
)

result = Rmod:::preproc_for(txt, "test_block")

# Should create 2 × 3 = 6 statements
expect_length(result, 6)

# Spot checks
expect_true(any(grepl("X15", result)))
expect_true(any(grepl("X17", result)))
expect_true(any(grepl("X25", result)))
expect_true(any(grepl("X27", result)))

# @FOR errors on negative ranges
txt = c(
"@FOR(@i = -2:2)",
"  statement",
"@ENDFOR"
)

expect_error(Rmod:::preproc_for(txt, "test_block"), class = "preproc_error")

# @FOR errors on zero in range
txt = c(
"@FOR(@i = 0:3)",
"  statement",
"@ENDFOR"
)

expect_error(Rmod:::preproc_for(txt, "test_block"), class = "preproc_error")

# @FOR errors on non-integer range
txt = c(
"@FOR(@i = 1.5:3.5)",
"  statement",
"@ENDFOR"
)

expect_error(Rmod:::preproc_for(txt, "test_block"), class = "preproc_error")

# @FOR errors on non-numeric range
txt = c(
"@FOR(@i = a:z)",
"  statement",
"@ENDFOR"
)

expect_error(Rmod:::preproc_for(txt, "test_block"), class = "preproc_error")

# @FOR errors on malformed range (multiple colons)
txt = c(
"@FOR(@i = 1:2:3)",
"  statement",
"@ENDFOR"
)

expect_error(Rmod:::preproc_for(txt, "test_block"), class = "preproc_error")

# @FOR single value range works
txt = c(
"@FOR(@i = 5:5)",
"  X@i: value",
"@ENDFOR"
)

result = Rmod:::preproc_for(txt, "test_block")

# Should create 1 statement
expect_length(result, 1)
expect_true(any(grepl("X5", result)))

# preproc_sugar + range expansion integration
txt = c("X@i: value | @i = 1:3")

result = txt |>
Rmod:::preproc_sugar() |>
Rmod:::preproc_for(keyword = "test_block")

# Should expand to 3 statements
expect_length(result, 3)
expect_true(any(grepl("X1", result)))
expect_true(any(grepl("X2", result)))
expect_true(any(grepl("X3", result)))

# preproc_sugar + chained ranges integration
txt = c("X@i@j: value | @i = 1:2 | @j = 5:6")

result = txt |>
Rmod:::preproc_sugar() |>
Rmod:::preproc_for(keyword = "test_block")

# Should expand to 2 × 2 = 4 statements
expect_length(result, 4)
expect_true(any(grepl("X15", result)))
expect_true(any(grepl("X16", result)))
expect_true(any(grepl("X25", result)))
expect_true(any(grepl("X26", result)))

# @FOR large range works efficiently
txt = c(
"@FOR(@i = 1:10)",
"  X@i: X@i[tt] = 1.0",
"@ENDFOR"
)

result = Rmod:::preproc_for(txt, "test_block")

# Should expand to 10 statements
expect_length(result, 10)
expect_true(any(grepl("X1", result)))
expect_true(any(grepl("X10", result)))

# @FOR mixed ranges and values in chained loop
txt = c(
"@FOR(@i = 1:2, 5 | @j = A, B)",
"  X@i@j: X@i@j[tt] = 1.0",
"@ENDFOR"
)

result = Rmod:::preproc_for(txt, "test_block")

# Should create (1, 2, 5) × (A, B) = 6 statements
expect_length(result, 6)
expect_true(any(grepl("X1A", result)))
expect_true(any(grepl("X2B", result)))
expect_true(any(grepl("X5A", result)))
expect_true(any(grepl("X5B", result)))

# X3A, X4A, etc. should NOT exist
expect_false(any(grepl("X3", result)))
expect_false(any(grepl("X4", result)))

# +++++ Tests for multiple ind-arguments in macro functions +++++

# @CESf creates one preproc string per ind-argument
pp = attr(macrofunc_parse("@CESf(Y, K, L, ind = j, ind = i)"), "preproc")
expect_length(pp, 2)
expect_true(grepl("@s = 0[j], [j\\,tt-1], [j\\,tt], [j\\,tt+1] | @z = [j] |", pp[1], fixed = TRUE))
expect_true(grepl("@s = 0[i], [i\\,tt-1], [i\\,tt], [i\\,tt+1] | @z = [i] |", pp[2], fixed = TRUE))

# multi-dimensional ind-arguments
pp = attr(macrofunc_parse("@CESf(Y, K, L, ind = j, k, ind = i, k, scale = A)"), "preproc")
expect_length(pp, 2)
expect_true(grepl("@z = [j\\,k]", pp[1], fixed = TRUE))
expect_true(grepl("@z = [i\\,k]", pp[2], fixed = TRUE))

# duplicated ind-arguments are ignored
expect_identical(attr(macrofunc_parse("@CESf(Y, K, L, ind = j, ind = j)"), "preproc"), attr(macrofunc_parse("@CESf(Y, K, L, ind = j)"), "preproc"))

# function definition is unaffected
expect_identical(as.vector(macrofunc_parse("@CESf(Y, K, L, ind = j, ind = i)")), as.vector(macrofunc_parse("@CESf(Y, K, L, ind = j)")))

# @CESf_calib, @CESd, @CESd_calib only use the first ind-argument
expect_identical(macrofunc_parse("@CESf_calib(Y, K, L, ind = j, ind = i)"), macrofunc_parse("@CESf_calib(Y, K, L, ind = j)"))
expect_identical(macrofunc_parse("@CESd(Y, K, L, ind = j, ind = i)"), macrofunc_parse("@CESd(Y, K, L, ind = j)"))
expect_identical(macrofunc_parse("@CESd_calib(Y, K, L, ind = j, ind = i)"), macrofunc_parse("@CESd_calib(Y, K, L, ind = j)"))

# @CESf_calib/@CDf_calib with aggtarget: indexed targets and aggregator target
expect_identical(as.vector(macrofunc_parse("@CESf_calib(Z, Y, Q, ind = j, aggtarget = T)"))[4],
                 "Z_target[j] := (shareY[j]^(1/sigZ[j]) * Y_target[j]^((sigZ[j] - 1)/sigZ[j]) + shareQ[j]^(1/sigZ[j]) * Q_target[j]^((sigZ[j] - 1)/sigZ[j]))^(sigZ[j]/(sigZ[j] - 1))")
expect_identical(as.vector(macrofunc_parse("@CDf_calib(Z, Y, Q, ind = j, aggtarget = T)"))[4], "Z_target[j] := Y_target[j]^shareY[j] * Q_target[j]^shareQ[j]")

# loop controls are ignored in macro functions (default dimensions are used)
expect_message(macrofunc_parse("@CESd(Y, K, L, ind = j) | j = 1:3"), pattern = "is ignored")
expect_identical(suppressMessages(macrofunc_parse("@CESd(Y, K, L, ind = j) | j = 1:3")), macrofunc_parse("@CESd(Y, K, L, ind = j)"))

# @CESd with two arguments aggregates over all indexed elements of the input
expect_identical(as.vector(macrofunc_parse("@CESd(X, x, ind = j)")),
                 c("x: x[j, tt] = sharex[j] * (pX[tt]/px[j, tt])^sigX * X[tt]",
                   "pX: pX[tt] = if (sigX == 1) prod_i(px[j, tt]^sharex[j], j) else sum_i(sharex[j] * px[j, tt]^(1 - sigX), j)^(1/(1 - sigX))"))
expect_identical(as.vector(macrofunc_parse("@CDd(X, x, ind = j, timeshares = T)")),
                 c("x: x[j, tt] = sharex[j, tt] * (pX[tt]/px[j, tt]) * X[tt]",
                   "pX: pX[tt] = prod_i(px[j, tt]^sharex[j, tt], j)"))
expect_identical(as.vector(macrofunc_parse("@CDd(X, x, ind = j, k)")),
                 c("x: x[j, k, tt] = sharex[j, k] * (pX[tt]/px[j, k, tt]) * X[tt]",
                   "pX: pX[tt] = prod_i(px[j, k, tt]^sharex[j, k], j, k)"))

# ind_aggr: cross-sectional index of aggregator (and elasticity), order follows ind
expect_identical(as.vector(macrofunc_parse("@CESd(X, x, sharename = a, ind = i, j, ind_aggr = i)")),
                 c("x: x[i, j, tt] = ax[i, j] * (pX[i, tt]/px[i, j, tt])^sigX[i] * X[i, tt]",
                   "pX: pX[i, tt] = if (sigX[i] == 1) prod_i(px[i, j, tt]^ax[i, j], j) else sum_i(ax[i, j] * px[i, j, tt]^(1 - sigX[i]), j)^(1/(1 - sigX[i]))"))
expect_identical(as.vector(macrofunc_parse("@CDd(X, x, ind = i, j, k, ind_aggr = k, i, scale = A)")),
                 c("x: x[i, j, k, tt] = sharex[i, j, k] * (pX[i, k, tt]/px[i, j, k, tt]) * X[i, k, tt]/A[i, k, tt]",
                   "pX: pX[i, k, tt] = prod_i(px[i, j, k, tt]^sharex[i, j, k], j)"))

# @CESd_calib and @CDd_calib with two arguments
expect_identical(as.vector(macrofunc_parse("@CESd_calib(X, x, ind = j)")),
                 "sharex[j] = xshare[j] * px0[j]^(sigX - 1)/sum_i(xshare[j] * px0[j]^(sigX - 1), j)")
expect_identical(as.vector(macrofunc_parse("@CDd_calib(X, x, ind = j, k)")), "sharex[j, k] = xshare[j, k]/sum_i(xshare[j, k], j, k)")
expect_identical(as.vector(macrofunc_parse("@CESd_calib(X, x, ind = i, j, ind_aggr = i, timeshares = T, pricename = P)")),
                 "sharex0[i, j] = xshare[i, j] * Px0[i, j]^(sigX[i] - 1)/sum_i(xshare[i, j] * Px0[i, j]^(sigX[i] - 1), j)")
expect_identical(as.vector(macrofunc_parse("@CESd_calib(X, x <- myxshare[j], ind = j)")),
                 "sharex[j] = myxshare[j] * px0[j]^(sigX - 1)/sum_i(myxshare[j] * px0[j]^(sigX - 1), j)")

# constant target values imply equal shares
expect_identical(as.vector(macrofunc_parse("@CESd_calib(X, x <- 0.3 + 0.4, ind = j)")), "sharex[j] = px0[j]^(sigX - 1)/sum_i(px0[j]^(sigX - 1), j)")
expect_identical(as.vector(macrofunc_parse("@CDd_calib(X, x <- 0.25, ind = i, j, ind_aggr = i)")), "sharex[i, j] = 1/count_i(j)")

# no brackets around (indexed) names, but around expressions
expect_identical(as.vector(macrofunc_parse("@CDd_calib(Y, K <- myK[j], L <- 0.3 + a, ind = j)")),
                 c("shareK[j] = myK[j]/(myK[j] + (0.3 + a))", "shareL[j] = (0.3 + a)/(myK[j] + (0.3 + a))"))

# invalid arguments
expect_error(macrofunc_parse("@CESd(X, x)"), pattern = "Invalid number of arguments")
expect_error(macrofunc_parse("@CDd_calib(X, x, ind_aggr = j)"), pattern = "Invalid number of arguments")
expect_error(macrofunc_parse("@CESd(Y, K, L, ind = j, ind_aggr = j)"), pattern = "requires exactly two arguments")
expect_error(macrofunc_parse("@CESd_calib(X, x, ind = j, ind_aggr = j)"), pattern = "strict subset")
expect_error(macrofunc_parse("@CESd(X, x, ind = j, ind_aggr = i)"), pattern = "strict subset")

# aliases for all index versions are applied in the model block
rmod_file = tempfile(fileext = ".Rmod")
writeLines(c(
  "dim:",
  "  tt = 1:10",
  "  i  = 1:2",
  "  j  = 1:2",
  "model:",
  "  X: X[i,j,tt] = Y[i,tt] * Y_K[j,tt] | i = 1:2 | j = 1:2",
  "func:",
  "  @CESf(Y, K, L, ind = j, ind = i)"
), rmod_file)
result = preprocRmod(rmod_file)[["model"]]
expect_true(grepl("Y(K[i, tt], L[i, tt], shareK[i], shareL[i], sigY[i])", result, fixed = TRUE))
expect_true(grepl("Y_K(K[j, tt], L[j, tt], shareK[j], shareL[j], sigY[j])", result, fixed = TRUE))
unlink(rmod_file)

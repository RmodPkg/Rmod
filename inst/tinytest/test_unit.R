# Test: Other unit tests

# CRAN-only tests ---------------------

txt_1 =
r"{
#-------------------------------------------------------------------------------

  J@x@s = J@x(K@s,Invnet@s)  | @s = 0, [tt], [tt+1] | @x = , _K, _I; Y@x@s = Y@x(K@s, L@s) | @s = 0, [tt], [tt+1] | @x = , _K, _L;
  U@x@s = U@x(cons@s,ell@s)  \
    | @s = 0, [tt], [tt+1] | @x = , _C, _L

#-------------------------------------------------------------------------------

}" |> strsplit("\n") |> unlist()

result_1 = c("J@x@s = J@x(K@s,Invnet@s)  | @s = 0, [tt], [tt+1] | @x = , _K, _I",
             "Y@x@s = Y@x(K@s, L@s) | @s = 0, [tt], [tt+1] | @x = , _K, _L",
             "U@x@s = U@x(cons@s,ell@s)   | @s = 0, [tt], [tt+1] | @x = , _C, _L")


txt_2 = c(
  "",
  "  betta = 0.99",
  "  alpha = 1.0/3.0",
  "  delta = 0.025",
  "  kap   = 0.5",
  "",
  "#-------------------------------------------------------------------------------",
  ""
)

expect_identical(Rmod:::cleanBlock(txt_1), result_1)
expect_silent(Rmod:::Rparsecheck_(txt_2))

# evalbrackets
expect_null(Rmod:::evalbrackets(NULL))
expect_identical(Rmod:::evalbrackets(character(0)), character(0))
expect_identical(Rmod:::evalbrackets("X[1 + 1] + y[1+1]"), "X[2] + y[2]")
expect_identical(Rmod:::evalbrackets("X[ 1 ]"), "X[1]")
expect_identical(Rmod:::evalbrackets("X[1]"), "X[1]")
expect_identical(Rmod:::evalbrackets("X[tt]"), "X[tt]")
expect_identical(Rmod:::evalbrackets("X[tt + 1+1] + X[tt+1]"), "X[tt + 2] + X[tt + 1]")
expect_identical(Rmod:::evalbrackets("X[tt - 1-1] + X[tt-1]"), "X[tt - 2] + X[tt - 1]")
expect_identical(Rmod:::evalbrackets("X[tt+1]"), "X[tt + 1]")
expect_identical(Rmod:::evalbrackets("X[tt + 0]"), "X[tt]")
expect_identical(Rmod:::evalbrackets("X[1 + 1, 2 + 3]"), "X[2, 5]")
expect_identical(Rmod:::evalbrackets("X[tt + 1, 2]"), "X[tt + 1, 2]")
expect_identical(Rmod:::evalbrackets("X[1, 2]"), "X[1, 2]")
expect_identical(Rmod:::evalbrackets("X[2 * 3]"), "X[6]")
expect_identical(Rmod:::evalbrackets("X[10 / 2]"), "X[5]")
expect_identical(Rmod:::evalbrackets(c("X[1 + 1]", "Y[2 * 3]")), c("X[2]", "Y[6]"))

# extract_ind: default loop controls with equal number of indices in all lines
expect_identical(Rmod:::extract_ind("K0[j, k] = 10")[[1]], c("j", "k"))

# rennamecode: code K__1 must not match K__10
tmp_namecode = data.frame(name = c("K[1, tt]", "K[10, tt]"), code = c("K__1", "K__10"))
expect_identical(Rmod:::rennamecode("K__1 + K__10", tmp_namecode, FALSE), "K[1, tt] + K[10, tt]")
expect_identical(Rmod:::rennamecode("K[1, tt] + K[10, tt]", tmp_namecode, TRUE), "K__1 + K__10")

# R2Cpp_expr: whole numbers are double literals in C++ (no integer division), indices stay integers
expect_identical(Rmod:::R2Cpp_expr("X[tt]^(1/3)"), "pow(X(tt), (1.0/3.0))")
expect_identical(Rmod:::R2Cpp_expr("X[2, tt + 1] * 2 - 0.5"), "X(1, tt + 1) * 2.0 - 0.5")
expect_identical(Rmod:::R2Cpp_expr(c("3", "1e-05")), c("3.0", "1e-05"))

# distribution functions
expect_identical(dgenbeta(0.5, 0.2, 0.5), dbeta(0.5, 0.2, 0.5))
expect_identical(pgenbeta(0.5, 0.2, 0.5), pbeta(0.5, 0.2, 0.5))
expect_false(identical(dgenbeta(0.5, 0.2, 0.5, min = 0.2), dbeta(0.5, 0.2, 0.5)))
expect_false(identical(pgenbeta(0.5, 0.2, 0.5, min = 0.2), pbeta(0.5, 0.2, 0.5)))

# additional Deriv rules
expect_equal(Deriv::Deriv(quote(pgenbeta(q, shape1, shape2)), "q"), quote(dgenbeta(q, shape1, shape2, 0, 1)))
expect_equal(Deriv::Deriv(quote(dgenbeta(q, shape1, shape2)), "q"), quote(((shape1 - 1)/q - (shape2 - 1)/(1 - q)) * dgenbeta(q, shape1, shape2, 0, 1)))

# find_common_terms_str / find_common_terms
r1 = Rmod:::find_common_terms_str(c("a = x*y + 1", "b = x*y + 2"))
expect_identical(r1$common_terms, list(.y1 = "x * y"))
expect_identical(r1$modified_exprs, list("a = .y1 + 1", "b = .y1 + 2"))

# no common terms
r2 = Rmod:::find_common_terms_str(c("a = x + y", "b = x - y"))
expect_identical(r2$common_terms, list())
expect_identical(r2$modified_exprs, list("a = x + y", "b = x - y"))

# nested common terms: larger term replaced first, smaller ones reused inside it
r3 = Rmod:::find_common_terms_str(c("a = log(x*y) + z", "b = log(x*y) * w"))
expect_identical(r3$common_terms, list(.y2 = "x * y", .y1 = "log(.y2)"))
expect_identical(r3$modified_exprs, list("a = .y1 + z", "b = .y1 * w"))

# trivial unary calls (e.g. -1) are ignored
r4 = Rmod:::find_common_terms_str(c("a = -1 + x", "b = -1 + y"))
expect_identical(r4$common_terms, list())

# parentheses are stripped around replaced names
r5 = Rmod:::find_common_terms_str(c("a = (x*y)*z", "b = (x*y)/z"))
expect_identical(r5$common_terms, list(.y1 = "x * y"))
expect_identical(r5$modified_exprs, list("a = .y1 * z", "b = .y1/z"))

# find_common_terms on expressions directly returns language objects
r6 = Rmod:::find_common_terms(list(quote(f(x, y) + 1), quote(g(f(x, y)))))
expect_identical(r6$common_terms, list(.y1 = quote(f(x, y))))
expect_identical(r6$modified_exprs[[2]], quote(g(.y1)))

# getpelems: dimensions are determined per index position
tmp_dimsobj = data.frame(name = c("i", "j", "k", "tt"), value = c(2L, 2L, 5L, 100L))
tmp_attrib  = data.frame(name = c("pZ", "X", "Y", "Q", "P", "S"), time = c(TRUE, TRUE, TRUE, TRUE, FALSE, TRUE),
                         calib_name = c("pZ0", "X0", "Y0", "Q0", "P", "S0"))
tmp_attrib$index = I(list(c("[1, tt]", "[j, tt - 1]", "[j, tt]", "[i, tt]"), "[k, tt]", "[k, j, tt]",
                          c("[i, j, tt]", "[j, i, tt]"), c("[1, 3]", "[2, 1]"), "[tt]"))
tmp_pelems = Rmod:::getpelems(tmp_attrib, tmp_dimsobj)
expect_equal(tmp_pelems$pelems, c(2, 5, 10, 4, 6, 1))
expect_equal(lapply(tmp_pelems$dims, as.numeric), list(2, 5, c(5, 2), c(2, 2), c(2, 3), 0))

# getpelems: different dimensions of named indices at the same position
tmp_attrib = data.frame(name = "pZ", time = TRUE, calib_name = "pZ0")
tmp_attrib$index = I(list(c("[j, tt]", "[k, tt]")))
expect_error(suppressMessages(Rmod:::getpelems(tmp_attrib, tmp_dimsobj)), class = "logic_error")

# getpelems: numeric index exceeds dimension of named index at the same position
tmp_attrib$index = I(list(c("[j, tt]", "[3, tt]")))
expect_error(suppressMessages(Rmod:::getpelems(tmp_attrib, tmp_dimsobj)), class = "logic_error")

# Rmoderr: marked code if numeric literals are written differently in the original code (e.g. 2 vs. 2.0)
rmoderr_mark = function(str_code, orig, ..., line = FALSE) {
  opt = options(cli.num_colors = 1); on.exit(options(opt))
  out = utils::capture.output(suppressMessages(Rmod:::Rmoderr(str_code, "err", orig_info = list(list(orig), "test.Rmod"), errortype = "grammar", ...)))
  coord = regmatches(out, regexpr("(?<=test\\.Rmod:)[0-9]+(?=:)", out, perl = TRUE))
  if (length(coord) == 0) return(NA_character_) # not found in original code
  code  = out[grepl(paste0("^\\s*", coord, " \\|"), out)]
  caret = out[grepl("^\\s+\\|.*\\^", out)]
  pos   = regexpr("\\^+", caret)
  mark  = substr(code, pos, pos + attr(pos, "match.length") - 1)
  return(if (line) paste0(coord, ": ", mark) else mark)
}

expect_equal(rmoderr_mark("foo[j] := 2 | j = 1:2", "  foo[j] := 2.0 | j = 1:2"), "foo[j] := 2.0 | j = 1:2")
expect_equal(rmoderr_mark("foo[j] := 0.1 | j = 1:2", "  foo[j] := 0.10 | j = 1:2"), "foo[j] := 0.10 | j = 1:2")
expect_equal(rmoderr_mark("y = 0.5 * x + 1e-04", "  y = .5 * x + 0.0001"), "y = .5 * x + 0.0001")
expect_equal(rmoderr_mark("y = if (a == 1) 2 else 3", "  y = if (a == 1.0) 2 else 3.0"), "y = if (a == 1.0) 2 else 3.0")
expect_equal(rmoderr_mark("y = if (a == 1) 2 else 3", "  y=if(a==1.0)2 else 3.0"), "y=if(a==1.0)2 else 3.0")
expect_equal(rmoderr_mark("K0[j] = x10 + 2L", "  K0[j] = x10 + 2L"), "K0[j] = x10 + 2L")
expect_equal(rmoderr_mark("y = 2 * x + zz", "  y = 2.0 * x + zz", pos1 = 13, pos2 = 14), "zz")
expect_equal(rmoderr_mark("y = 0.5 * x + 1e-04", "  y = .5 * x + 0.0001", pos1 = 5, pos2 = 5), ".5")
expect_equal(rmoderr_mark("y = 0.5 * x + 1e-04", "  y = .5 * x + 0.0001", pos1 = 15, pos2 = 19), "0.0001")
expect_equal(rmoderr_mark("  y = 2 * x  ", "  y=2.0*x"), "y=2.0*x") # spaced str_code matches space-free original
expect_equal(rmoderr_mark("y=2*x+zz", "  y = 2.0 * x + zz", pos1 = 7, pos2 = 8), "zz") # space-free str_code still works
expect_equal(rmoderr_mark("diff = else2 + 1", "  diff = else2 + 1.0"), "diff = else2 + 1.0") # identifiers containing if/else not mangled
expect_true(is.na(rmoderr_mark("diff = 1", "  d if f = 1"))) # word boundary preserved
expect_true(is.na(rmoderr_mark("y = 2 * x", "  y = 2.0 * z"))) # different names are not matched

# Rmoderr: fallback (not found in original code) preserves spaced str_code and pos1..pos2 span
tmp_fb = {
  opt = options(cli.num_colors = 1); on.exit(options(opt))
  utils::capture.output(suppressMessages(Rmod:::Rmoderr("y = 2 * x + zz", "err", pos1 = 13, pos2 = 14,
                                                        orig_info = list(list("other = 1"), "test.Rmod"), errortype = "grammar")))
}
expect_equal(substr(tmp_fb[3], regexpr("\\^+", tmp_fb[4]), regexpr("\\^+", tmp_fb[4]) + attr(regexpr("\\^+", tmp_fb[4]), "match.length") - 1), "zz")

# Rmoderr: prefer the line with equal numeric values, otherwise fall back to first match
expect_equal(rmoderr_mark("y = 2 * x", c("  y = 3 * x", "  y = 2.0 * x"), line = TRUE), "2: y = 2.0 * x")
expect_equal(rmoderr_mark("y = 0.1 * x", c("  y = 0.12 * x", "  y = 0.10 * x"), line = TRUE), "2: y = 0.10 * x")
expect_equal(rmoderr_mark("y = 1e-04 * x", c("  y = 0.001 * x", "  y = 0.0001 * x"), line = TRUE), "2: y = 0.0001 * x")
expect_equal(rmoderr_mark("y = 2 * x", c("  y = 3 * x", "  y = 4 * x"), line = TRUE), "1: y = 3 * x")
expect_equal(rmoderr_mark("y = x", c("  z = 1", "  y = x"), line = TRUE), "2: y = x") # no numeric literals

# Rmoderr: equal numeric values are preferred over all files (e.g. @INCLUDE), not just the first file with a match
tmp_out = utils::capture.output(suppressMessages(Rmod:::Rmoderr("y = 2 * x", "err", errortype = "grammar",
                                                               orig_info = list(list("  y = 3 * x", "  y = 2.0 * x"), c("a.Rmod", "b.Rmod")))))
expect_true(any(grepl("b.Rmod:1:3", tmp_out, fixed = TRUE)))

# versioned derivative cache filename and outdated cache detection
expect_identical(Rmod:::cache_filename(package_version("0.2.0")), "cache_Deriv_0.2.rds")
expect_identical(Rmod:::cache_filename(package_version("1.12.3")), "cache_Deriv_1.12.rds")

tmp_cachedir = file.path(tempdir(), "cache_test")
dir.create(tmp_cachedir, showWarnings = FALSE)
file.create(file.path(tmp_cachedir, c("cache_Deriv.rds", "cache_Deriv_0.1.rds", "cache_Deriv_0.2.rds", "other.rds")))
expect_identical(Rmod:::sortN(Rmod:::old_cache_files(tmp_cachedir, "cache_Deriv_0.2.rds")), c("cache_Deriv.rds", "cache_Deriv_0.1.rds"))
unlink(tmp_cachedir, recursive = TRUE)

# clear_cache(old_only = TRUE/FALSE) using an isolated XDG_CACHE_HOME (when respected by rappdirs)
tmp_xdg = file.path(tempdir(), "xdg_cache_test")
dir.create(tmp_xdg, showWarnings = FALSE)
old_xdg = Sys.getenv("XDG_CACHE_HOME", unset = NA_character_)
Sys.setenv(XDG_CACHE_HOME = tmp_xdg)
if (requireNamespace("rappdirs", quietly = TRUE) && startsWith(normalizePath(rappdirs::user_cache_dir(appname = "Rmod"), winslash = "/", mustWork = FALSE),
                                                               normalizePath(tmp_xdg, winslash = "/", mustWork = FALSE))) {
  tmp_rmod_cache = rappdirs::user_cache_dir(appname = "Rmod")
  dir.create(tmp_rmod_cache, recursive = TRUE, showWarnings = FALSE)
  cur_file = Rmod:::cache_filename()
  file.create(file.path(tmp_rmod_cache, c("cache_Deriv.rds", "cache_Deriv_0.0.rds", cur_file)))

  suppressMessages(clear_cache(old_only = TRUE))
  expect_identical(list.files(tmp_rmod_cache), cur_file)

  suppressMessages(clear_cache(old_only = FALSE))
  expect_false(dir.exists(tmp_rmod_cache))
}
if (is.na(old_xdg)) Sys.unsetenv("XDG_CACHE_HOME") else Sys.setenv(XDG_CACHE_HOME = old_xdg)
unlink(tmp_xdg, recursive = TRUE)

# natural sort with C collation: orderN, sortN, sortdf
expect_identical(Rmod:::sortN(NULL), NULL)
expect_identical(Rmod:::sortN(character(0)), character(0))
expect_identical(Rmod:::orderN(character(0)), integer(0))
expect_identical(Rmod:::sortN("A0[1]"), "A0[1]")
expect_identical(
  Rmod:::sortN(c("A0[1]", "A0[10]", "A0[11]", "A0[2]", "A0[3]", "A0[20]", "A0[30]")),
  c("A0[1]", "A0[2]", "A0[3]", "A0[10]", "A0[11]", "A0[20]", "A0[30]")
)
expect_identical(
  Rmod:::sortN(c("X0[2, 1]", "X0[1, 10]", "X0[1, 2]", "X0[10, 1]", "X0[1, 1]")),
  c("X0[1, 1]", "X0[1, 2]", "X0[1, 10]", "X0[2, 1]", "X0[10, 1]")
)
expect_identical(Rmod:::sortN(c("a", "A", "b", "B")), c("A", "B", "a", "b"))
expect_identical(Rmod:::sortN(c("a01", "a1", "a001", "a2", "a10")), c("a001", "a01", "a1", "a2", "a10"))
expect_identical(Rmod:::sortN(c("a1", "a10", NA, "a2", "")), c("", "a1", "a2", "a10"))
expect_identical(Rmod:::sortN(c("a1", "a10", NA, "a2", ""), na.last = TRUE), c("", "a1", "a2", "a10", NA))
expect_identical(Rmod:::sortN(c("a1", "a10", NA, "a2", ""), na.last = FALSE), c(NA, "", "a1", "a2", "a10"))
expect_identical(Rmod:::sortN(c("a1", "a10", NA, "a2", ""), decreasing = TRUE), c("a10", "a2", "a1", ""))
expect_identical(Rmod:::sortN(c(-2, -10, 0, 1, -1, 10)), c(-10, -2, -1, 0, 1, 10))
expect_identical(
  Rmod:::sortdf(data.frame(name = c("A0[10]", "A0[2]", "A0[1]"), val = c(10, 2, 1)))[["name"]],
  c("A0[1]", "A0[2]", "A0[10]")
)

# dim_coverage_check / dim_coverage_error (per-variable instance coverage & bounds)
expect_identical(Rmod:::expected_pelem_names("X", 0, 1), "X")
expect_identical(Rmod:::expected_pelem_names("X", 1, 1), "X[1]")
expect_identical(Rmod:::expected_pelem_names("A", 3, 3), c("A[1]", "A[2]", "A[3]"))
expect_identical(Rmod:::expected_pelem_names("K", c(2, 2), 4), c("K[1, 1]", "K[2, 1]", "K[1, 2]", "K[2, 2]"))
expect_identical(Rmod:::expected_pelem_names("A", 0, 0), character(0))
expect_identical(Rmod:::expected_pelem_names("A", -1, -1), character(0))

tmp_vpel = data.frame(name = c("A", "K", "X"), pelems = c(3, 4, 1), dims = I(list(3, c(2, 2), 0)), time = c(TRUE, TRUE, TRUE), calib_name = c("A0", "K0", "X0"))
tmp_ppel = data.frame(name = c("gam", "p0", "r"), pelems = c(3, 2, 1), dims = I(list(3, 2, 0)), time = c(TRUE, FALSE, TRUE), calib_name = c("gam0", "p0", "r0"))

# all variable instances covered; unused parameter slice gam[3] is allowed
tmp_ok = Rmod:::dim_coverage_check(
  vars_pelems   = tmp_vpel,
  vars_actual   = c("A[1]", "A[2]", "A[3]", "K[1, 1]", "K[2, 1]", "K[1, 2]", "K[2, 2]", "X"),
  params_pelems = tmp_ppel,
  params_actual = c("gam[1, tt]", "gam[2, tt]", "p0[1]", "p0[2]", "r[tt]")
)
expect_identical(nrow(tmp_ok), 0L)

# missing variable instances (1D and 2D) and out-of-bounds variable & parameter indices
tmp_bad = Rmod:::dim_coverage_check(
  vars_pelems   = tmp_vpel,
  vars_actual   = c("A[0]", "A[1]", "A[2]", "K[1, 1]", "K[2, 1]", "K[1, 2]", "X"),
  params_pelems = tmp_ppel,
  params_actual = c("gam[1, tt]", "gam[4, tt]", "p0[1]", "r[tt]")
)
expect_identical(nrow(tmp_bad), 4L)
expect_identical(tmp_bad[["kind"]], c("variable", "variable", "variable", "parameter"))
expect_identical(tmp_bad[["name"]], c("A", "A", "K", "gam"))
expect_identical(tmp_bad[["issue"]], c("out_of_bounds", "missing", "missing", "out_of_bounds"))
expect_identical(tmp_bad[["items"]][[1]], "A[0]")
expect_identical(tmp_bad[["items"]][[2]], "A[3]")
expect_identical(tmp_bad[["items"]][[3]], "K[2, 2]")
expect_identical(tmp_bad[["items"]][[4]], "gam[4]")

# dim_coverage_error: throws logic_error and truncates long item lists
expect_error(suppressMessages(Rmod:::dim_coverage_error(tmp_bad, max_show = 10L)), class = "logic_error")
tmp_many = Rmod:::dim_coverage_check(
  vars_pelems = data.frame(name = "A", pelems = 15, dims = I(list(15)), time = TRUE, calib_name = "A0"),
  vars_actual = c("A[1]", "A[2]")
)
tmp_msg = NULL
expect_error(
  withCallingHandlers(Rmod:::dim_coverage_error(tmp_many, max_show = 5L),
                      message = function(m) { tmp_msg <<- c(tmp_msg, conditionMessage(m)); invokeRestart("muffleMessage") }),
  class = "logic_error"
)
expect_true(any(grepl("only first 5 shown", tmp_msg, fixed = TRUE)))

# compileRmod integration tests for dimension coverage & bounds (label-independent)
tmp_covdir = file.path(tempdir(), "dim_coverage_test")
dir.create(tmp_covdir, showWarnings = FALSE)
write_cov_rmod = function(lines, nm) {
  f = file.path(tmp_covdir, paste0(nm, ".Rmod"))
  writeLines(lines, f)
  return(f)
}

lc_rmod = function(dim_a = "1:3", flip = FALSE, eq_a2 = "A[a, tt] = (1 + r[tt]) * A[a - 1, tt - 1] + y[a, tt] - Cons[a, tt] | a = 2:3",
                   eq_c1 = "Cons[a + 1, tt + 1] = (betta * (1 + r[tt + 1]) * gam[a, tt])^sigC * Cons[a, tt] | a = 1:2",
                   eq_c2 = "Cons[3, tt] = (1 + r[tt]) * A[2, tt - 1] + y[3, tt]") {
  lbl_a = if (flip) "Cons" else "A"
  lbl_c = if (flip) "A" else "Cons"
  c(
    "dim:",
    paste0("  a  = ", dim_a),
    "  tt = 1:20",
    "model:",
    paste0("  ", lbl_a, ": A[1, tt] = y[1, tt] - Cons[1, tt]"),
    paste0("  ", lbl_a, ": ", eq_a2),
    paste0("  ", lbl_c, ": ", eq_c1),
    paste0("  ", lbl_c, ": ", eq_c2),
    "calib:",
    "  y0[a]   = 2",
    "  r0      = 0.05",
    "  gam0[a] = 0.99",
    "  betta   = 0.99",
    "  sigC    = 0.5"
  )
}

# valid model (gam[3, tt] unused is allowed), both normal and flipped declarations
expect_silent(compileRmod(write_cov_rmod(lc_rmod(dim_a = "1:3", flip = FALSE), "lc_ok"), run = "no_load", use_cache = FALSE, verbose = FALSE))
expect_silent(compileRmod(write_cov_rmod(lc_rmod(dim_a = "1:3", flip = TRUE), "lc_flip_ok"), run = "no_load", use_cache = FALSE, verbose = FALSE))

# unexhausted dimension (a = 1:4 while equations only cover 1:3), both normal and flipped
expect_error(suppressMessages(compileRmod(write_cov_rmod(lc_rmod(dim_a = "1:4", flip = FALSE), "lc_missing"), run = "no_load", use_cache = FALSE, verbose = FALSE)), class = "logic_error")
expect_error(suppressMessages(compileRmod(write_cov_rmod(lc_rmod(dim_a = "1:4", flip = TRUE), "lc_flip_missing"), run = "no_load", use_cache = FALSE, verbose = FALSE)), class = "logic_error")

# out-of-bounds variable indices after unrolling: Cons[4, tt + 1] and A[0, tt - 1]
expect_error(suppressMessages(compileRmod(write_cov_rmod(lc_rmod(eq_c1 = "Cons[a + 1, tt + 1] = (betta * (1 + r[tt + 1]) * gam[a, tt])^sigC * Cons[a, tt] | a = 1:3"), "lc_oob_hi"),
                                          run = "no_load", use_cache = FALSE, verbose = FALSE)), class = "logic_error")
expect_error(suppressMessages(compileRmod(write_cov_rmod(lc_rmod(eq_a2 = "A[a, tt] = (1 + r[tt]) * A[a - 1, tt - 1] + y[a, tt] - Cons[a, tt] | a = 1:3"), "lc_oob_zero"),
                                          run = "no_load", use_cache = FALSE, verbose = FALSE)), class = "logic_error")

# out-of-bounds parameter index after unrolling: gam[4, tt]
expect_error(suppressMessages(compileRmod(write_cov_rmod(lc_rmod(eq_c1 = "Cons[a + 1, tt + 1] = (betta * (1 + r[tt + 1]) * gam[a + 2, tt])^sigC * Cons[a, tt] | a = 1:2"), "lc_param_oob"),
                                          run = "no_load", use_cache = FALSE, verbose = FALSE)), class = "logic_error")

# matching total equation count (6 == 6), but Cons[3] never appears (extra equation for A)
rmod_match_cnt = c(
  "dim:",
  "  a = 1:3",
  "  tt = 1:20",
  "model:",
  "  A: A[a, tt] = 1 + a | a = 1:3",
  "  A: A[1, tt] = 2",
  "  Cons: Cons[a, tt] = A[a, tt] | a = 1:2"
)
expect_error(suppressMessages(compileRmod(write_cov_rmod(rmod_match_cnt, "match_cnt_missing"), run = "no_load", use_cache = FALSE, verbose = FALSE)), class = "logic_error")

# sparse literal indexing gap (Y[1] and Y[3], missing Y[2])
rmod_sparse = c(
  "dim:",
  "  tt = 1:20",
  "model:",
  "  Y: Y[1, tt] = 1",
  "  Y: Y[3, tt] = 3"
)
expect_error(suppressMessages(compileRmod(write_cov_rmod(rmod_sparse, "sparse_gap"), run = "no_load", use_cache = FALSE, verbose = FALSE)), class = "logic_error")

# 2D variable with missing (2, 2) instance
rmod_2d = c(
  "dim:",
  "  j = 1:2",
  "  k = 1:2",
  "  tt = 1:20",
  "model:",
  "  K: K[j, 1, tt] = 1 | j = 1:2",
  "  K: K[1, k, tt] = 1 | k = 2"
)
expect_error(suppressMessages(compileRmod(write_cov_rmod(rmod_2d, "missing_2d"), run = "no_load", use_cache = FALSE, verbose = FALSE)), class = "logic_error")

unlink(tmp_covdir, recursive = TRUE)

# Dynare macro processor and importmod()

expand = function(x, ...) Rmod:::macro_expand(x, ...)$text

# define / for / substitution
x = expand(c("@#define n = 3", "@#for i in 1:n", "a@{i} b@{i}", "@#endfor"))
expect_equal(x, c("a1 b1", "a2 b2", "a3 b3"))

# nested loops, glued names and strings
x = expand(c("@#for i in [\"x\", \"y\"]", "@#for j in 1:2", "v_@{j}_@{i}", "@#endfor", "@#endfor"))
expect_equal(x, c("v_1_x", "v_2_x", "v_1_y", "v_2_y"))

# conditionals
x = expand(c("@#define flag = 0", "@#if flag", "A", "@#elseif n2 == 1", "B", "@#else", "C", "@#endif"), defines = list(n2 = 2))
expect_equal(x, "C")
x = expand(c("@#if flag", "A", "@#else", "C", "@#endif"), defines = list(flag = TRUE))
expect_equal(x, "A")

# user defines take precedence
x = expand(c("@#define n = 2", "@#for i in 1:n", "z@{i}", "@#endfor"), defines = list(n = 3))
expect_equal(length(x), 3)

# macro functions and expressions
x = expand(c("@#define f(a) = a^2 + 1", "y = @{f(3)};", "z = @{2 * 3 + 1};"))
expect_equal(x, c("y = 10;", "z = 7;"))

# unhandled directives warn
expect_equal(length(Rmod:::macro_expand("@#echo 'hi'")$warn), 1)

# end-to-end import ---------------------------------------------

mod = c(
  "@#define n = 2",
  "var",
  "@#for i in 1:n",
  "  k@{i} y@{i}",
  "@#endfor",
  "  s;",
  "varexo",
  "@#for i in 1:n",
  "  e@{i}",
  "@#endfor",
  ";",
  "predetermined_variables",
  "@#for i in 1:n",
  "  k@{i}",
  "@#endfor",
  ";",
  "parameters delta",
  "@#for i in 1:n",
  "  a@{i}",
  "@#endfor",
  ";",
  "delta = 0.1;",
  "@#for i in 1:n",
  "a@{i} = 0.3;",
  "@#endfor",
  "model;",
  "@#for i in 1:n",
  "k@{i}(+1) = (1-delta)*k@{i} + y@{i};",
  "y@{i} = a@{i}*s + e@{i}(-1);",
  "@#endfor",
  "s = 0",
  "@#for i in 1:n",
  "  + y@{i}",
  "@#endfor",
  ";",
  "end;"
)

tmp = tempfile(fileext = ".mod")
writeLines(mod, tmp)

for (m in c("expand", "Rmod")) {
  out = importmod(tmp, outfile = NULL, macros = m)
  txt = paste(out, collapse = "\n")
  expect_false(grepl("transl_error", txt), info = m)
  expect_false(grepl("\\[tt\\]\\[tt", txt), info = m)
  expect_false(grepl("(?<![@A-Za-z0-9_])(i|n)\\[tt\\]", txt, perl = TRUE), info = m)
}

out = importmod(tmp, outfile = NULL, macros = "expand")
expect_true(any(grepl("^\\s*k1\\|predet: k1\\[tt\\+1\\] = \\(1-delta\\)\\*k1\\[tt\\] \\+ y1\\[tt\\]$", out)))
expect_true(any(grepl("e2\\[tt-1\\]", out)))
# dangling sum statement ends up on one line
expect_true(any(grepl("s\\[tt\\] = 0 \\+ y1\\[tt\\] \\+ y2\\[tt\\]", out)))
expect_true(any(grepl("^\\s*a2 = 0.3$", out)))

out = importmod(tmp, outfile = NULL, macros = "Rmod")
expect_true(any(grepl("@FOR\\(@i = 1:2\\)", out)))
expect_true(any(grepl("k@i\\|predet: k@i\\[tt\\+1\\]", out)))
expect_true(any(grepl("^\\s*@ENDFOR", out)))

expect_error(importmod(tmp, outfile = NULL, macros = "foo"))

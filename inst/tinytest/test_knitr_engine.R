# Test: knitr engine for {rmod} code chunks support

source("helper.R", local = TRUE)

# CRAN-only tests --------------------------------------
path_knitr = file.path(system.file(package = "Rmod"), "tinytest", "knitr")

# helper: class of every token, NA collapsed to "."
tok_classes = function(code) {
  cls = vapply(Rmod:::rmod_tokenize(code), function(t) if (is.na(t$class)) "." else t$class, character(1))
  return(cls)
}

# helper: text of every token
tok_texts = function(code) {
  return(vapply(Rmod:::rmod_tokenize(code), function(t) t$text, character(1)))
}

# helper: build a chunk option list with sensible defaults
chunk_opts = function(...) {
  base = list(code = "a = 1", echo = TRUE, eval = TRUE, results = "markup",
              include = TRUE, label = "lbl", engine.opts = NULL)
  return(modifyList(base, list(...)))
}

# helper: run the engine with a fresh per-document preamble flag
run_engine = function(opts) {
  knitr::opts_knit$set(rmod.preamble.emitted = NULL)
  return(as.character(Rmod:::rmod_engine(opts)))
}

# Test: registration ---

# the engine is registered by .onLoad()
expect_true("rmod" %in% names(knitr::knit_engines$get()))
expect_identical(knitr::knit_engines$get("rmod"), Rmod:::rmod_engine)

# ... and registering it did not disturb any of the built-in engines
expect_true(all(c("R", "python", "bash", "sql") %in% names(knitr::knit_engines$get())))

# Test: keyword list is shared with the parser ---

expect_true(is.character(Rmod:::Rmod_block_keywords()))
expect_equal(length(Rmod:::Rmod_block_keywords()), 9L)
expect_true(all(c("model", "func", "calib", "preproc", "option",
                  "dim", "startguess", "run", "prerun") %in% Rmod:::Rmod_block_keywords()))

# every keyword is highlighted as a block heading when it opens a line
for (kw in Rmod:::Rmod_block_keywords()) {
  expect_equal(tok_classes(paste0(kw, ":"))[1], "fu")
  expect_equal(tok_texts(paste0(kw, ":"))[1], paste0(kw, ":"))
}

# indented headings count too
expect_equal(tok_classes("   model:")[2], "fu")

# a heading in the middle of a line does not
expect_equal(tok_classes("x = model:")[1], "va")

# "end" terminates a block ...
expect_equal(tok_classes("end"), "fu")

# ... but must not swallow the start of a longer identifier (regression)
expect_equal(tok_texts("endogenous = 1")[1], "endogenous")
expect_equal(tok_classes("endogenous = 1")[1], "va")
expect_equal(tok_texts("end.point")[1], "end.point")

# keywords that are *not* block headings are left alone
expect_equal(tok_classes("tend:")[1], "va")
expect_equal(tok_classes("partial:")[1], "va")
expect_equal(tok_classes("const:")[1], "va")
expect_equal(tok_classes("Rmodctrl:")[1], "va")
expect_equal(tok_classes("Rmodfunc:")[1], "va")

# Test: tokenizer classes ---

# all function calls get the same class, as in {r} chunks (no separate class
# for Rmod builtins)
expect_equal(tok_classes("log(x)")[1], "fu")
expect_equal(tok_classes("sqrt(x)")[1], "fu")
expect_equal(tok_classes("myfunc(x)")[1], "fu")

# the "@" slot syntax that breaks R's parser
expect_equal(tok_classes("Y@x@s"), c("va", "op", "va", "op", "va"))

# comments, strings, numbers, operators
expect_equal(tok_classes("# hello"), "co")
expect_equal(tok_classes("\"abc\""), "st")
expect_equal(tok_classes("1.5e3"), "fl")
expect_equal(tok_classes("TRUE"), "cn")
expect_equal(tok_classes("if"), "cf")
expect_equal(tok_classes("function"), "kw")

# the tokenizer is total: it consumes every character exactly once
for (code in c("x = 1", "preproc:\n  K = \\n\n    Capital", "@@@|||", "")) {
  expect_equal(paste(tok_texts(code), collapse = ""), code)
}

# Test: chunk options ---

# include = FALSE suppresses everything
expect_equal(run_engine(chunk_opts(include = FALSE)), "")

# echo = FALSE suppresses the source
expect_false(grepl("sourceCode", run_engine(chunk_opts(echo = FALSE))))

# echo = <numeric> selects lines
out = run_engine(chunk_opts(code = c("a = 1", "b = 2", "c = 3"), echo = 2))
expect_true(grepl(">b<", out))
expect_false(grepl(">a<", out))
expect_false(grepl(">c<", out))

# echo = <negative> drops lines
out = run_engine(chunk_opts(code = c("a = 1", "b = 2"), echo = -1))
expect_false(grepl(">a<", out))
expect_true(grepl(">b<", out))

# results = "hide" suppresses the output block
out = run_engine(chunk_opts(results = "hide", engine.opts = list(run = function(code) "RAN")))
expect_false(grepl("RAN", out))

# ... while the default shows it
out = run_engine(chunk_opts(engine.opts = list(run = function(code) "RAN")))
expect_true(grepl("RAN", out))
expect_true(grepl("<pre class=\"output\">", out))

# a failing runner is reported as an error block, not propagated
out = run_engine(chunk_opts(engine.opts = list(run = function(code) stop("boom"))))
expect_true(grepl("<pre class=\"error\">", out))
expect_true(grepl("boom", out))

# eval = FALSE does not call the runner
out = run_engine(chunk_opts(eval = FALSE, engine.opts = list(run = function(code) stop("must not run"))))
expect_false(grepl("must not run", out))

# Test: HTML rendering ---

html = Rmod:::rmod_highlight("a = 1", id = "rmod-lbl")

# wrapped in div.sourceCode, like pandoc wraps {r} chunks: needed for both the
# bslib "div>div>pre" full-bleed rule and pkgdown.js's copy button
expect_true(grepl("^<div class=\"sourceCode\" id=\"rmod-lbl\">", html))

# tagged "rmod sourceCode", never "sourceCode r", so downlit leaves it alone
expect_true(grepl("<pre class=\"rmod sourceCode\">", html))
expect_false(grepl("sourceCode r\"", html))

# HTML metacharacters are escaped
expect_true(grepl("&lt;", Rmod:::rmod_highlight("a <- b")))
expect_true(grepl("&amp;", Rmod:::rmod_highlight("a & b")))

# ids are deterministic, derived from the chunk label (no session state)
expect_equal(Rmod:::rmod_chunk_id("my chunk"), "rmod-my-chunk")
expect_equal(Rmod:::rmod_chunk_id("a.b"), "rmod-a-b")
expect_null(Rmod:::rmod_chunk_id(NULL))
expect_equal(run_engine(chunk_opts(label = "lab1")), run_engine(chunk_opts(label = "lab1")))

# Test: fallback definitions, emitted once per document ---

opts = chunk_opts()

knitr::opts_knit$set(rmod.preamble.emitted = NULL)
first  = as.character(Rmod:::rmod_engine(opts))
second = as.character(Rmod:::rmod_engine(opts))

# the HTML fallback stylesheet is emitted exactly once ...
expect_true(grepl("@layer rmod-fallback", first, fixed = TRUE))
expect_false(grepl("@layer rmod-fallback", second, fixed = TRUE))

# ... in a cascade layer, so it always loses to pandoc's / pkgdown's own rules
expect_true(grepl("<style>", first, fixed = TRUE))

knitr::opts_knit$set(rmod.preamble.emitted = NULL)

# the LaTeX fallback uses \providecommand so it never clashes with the
# definitions pandoc or pinp.cls may already have made
latex = Rmod:::rmod_latex_preamble()
expect_false(grepl("\\newcommand{\\CommentTok}", latex, fixed = TRUE))
expect_true(grepl("\\providecommand{\\CommentTok}", latex, fixed = TRUE))

# it defines its own verbatim environment rather than aliasing pandoc's
# (fancyvrb scans for a literal \end{Highlighting}), but does alias Shaded,
# which is an ordinary environment in both pandoc and pinp.cls
expect_true(grepl("DefineVerbatimEnvironment{RmodHighlighting}", latex, fixed = TRUE))
expect_true(grepl("\\newenvironment{RmodShaded}{\\Shaded}{\\endShaded}", latex, fixed = TRUE))

# no \usepackage: the block lands in the document body, not the preamble
expect_false(grepl("usepackage", latex, fixed = TRUE))

# the block is self-guarded, so emitting it twice is a no-op rather than a
# fatal "Command \RmodShaded already defined". knitr restores opts_knit around
# *every child document*, so a document built from several children that each
# contain {rmod} chunks really does receive several copies.
expect_true(grepl("\\ifcsname RmodDefsLoaded\\endcsname\\else", latex, fixed = TRUE))
expect_true(grepl("\\let\\RmodDefsLoaded\\@empty", latex, fixed = TRUE))

# every \newenvironment sits inside that guard
guard_open = regexpr("\\ifcsname RmodDefsLoaded", latex, fixed = TRUE)
expect_true(guard_open > 0)
expect_true(all(gregexpr("\\newenvironment", latex, fixed = TRUE)[[1]] > guard_open))

# \ifcsname, not \@ifundefined: the latter globally makes the tested name mean
# \relax, which would poison the foreign names we probe for
expect_false(grepl("@ifundefined", latex, fixed = TRUE))
expect_true(grepl("\\ifcsname Shaded\\endcsname", latex, fixed = TRUE))
expect_true(grepl("\\ifcsname DefineVerbatimEnvironment\\endcsname", latex, fixed = TRUE))

# \let rather than \global\let, so flag and definitions share one scope
expect_false(grepl("\\global\\let\\RmodDefsLoaded", latex, fixed = TRUE))

# \if / \else / \fi are balanced (3 conditionals, 3 \else, 3 \fi)
expect_equal(length(gregexpr("\\ifcsname", latex, fixed = TRUE)[[1]]), 3L)
expect_equal(length(gregexpr("\n\\else", latex, fixed = TRUE)[[1]]), 2L)
expect_equal(length(gregexpr("\\fi", latex, fixed = TRUE)[[1]]), 3L)

# Test: LaTeX rendering ---

tex = Rmod:::rmod_highlight_latex("preproc:\n  y = log(x) # 100% {a} _b_ $c$ & d\n")

expect_true(grepl("\\begin{RmodShaded}", tex, fixed = TRUE))
expect_true(grepl("\\begin{RmodHighlighting}[]", tex, fixed = TRUE))
expect_true(grepl("\\FunctionTok{preproc:}", tex, fixed = TRUE))
expect_true(grepl("\\FunctionTok{log}", tex, fixed = TRUE))

# every LaTeX metacharacter is escaped (this is what lets the same body work
# both inside fancyvrb's Highlighting and inside the plain fallback)
expect_true(grepl("100\\%", tex, fixed = TRUE))
expect_true(grepl("\\{a\\}", tex, fixed = TRUE))
expect_true(grepl("\\_b\\_", tex, fixed = TRUE))
expect_true(grepl("\\$c\\$", tex, fixed = TRUE))
expect_true(grepl("\\&", tex, fixed = TRUE))
expect_true(grepl("\\textbackslash{}", Rmod:::rmod_latex_escape("a\\b"), fixed = TRUE))

# a macro never spans a line break (fancyvrb would choke on that)
tex = Rmod:::rmod_highlight_latex("\"line one\nline two\"")
for (line in strsplit(tex, "\n", fixed = TRUE)[[1]]) {
  expect_equal(lengths(regmatches(line, gregexpr("{", line, fixed = TRUE))),
               lengths(regmatches(line, gregexpr("}", line, fixed = TRUE))))
}

# Coverage/Full tests ------------------------------
if ((Sys.getenv("RMOD_TEST_FULL") == "true") || (Sys.getenv("R_COVR") == "true")) {

# Test: end-to-end: a document with no {r} chunk at all ---
# pandoc only emits its highlighting definitions when it has highlighted a real
# code block, so these two would fail outright without the fallbacks above.

if (requireNamespace("rmarkdown", quietly = TRUE) && rmarkdown::pandoc_available()) {

  out_html = file.path(path_tmp, "rmod-only.html")
  expect_silent(rmarkdown::render(
    file.path(path_knitr, "rmod-only.Rmd"),
    output_file = out_html, quiet = TRUE
  ))
  expect_true(file.exists(out_html))

  html = paste(readLines(out_html, warn = FALSE), collapse = "\n")
  expect_true(grepl("@layer rmod-fallback", html, fixed = TRUE))
  expect_true(grepl("rmod sourceCode", html, fixed = TRUE))
  expect_true(grepl("<span class=\"fu\">log</span>", html, fixed = TRUE))

  # the stylesheet is emitted once, not once per chunk
  expect_equal(lengths(regmatches(html, gregexpr("@layer rmod-fallback", html, fixed = TRUE))), 1L)

  if (requireNamespace("tinytex", quietly = TRUE) && tinytex::is_tinytex()) {

    out_pdf = file.path(path_tmp, "rmod-only.pdf")
    expect_silent(rmarkdown::render(
      file.path(path_knitr, "rmod-only-pdf.Rmd"),
      output_file = out_pdf, quiet = TRUE
    ))
    expect_true(file.exists(out_pdf))

    out_pdf = file.path(path_tmp, "two-children.pdf")
    expect_silent(rmarkdown::render(
      file.path(path_knitr, "two-children.Rmd"),
      output_file = out_pdf, quiet = TRUE, intermediates_dir = path_tmp
    ))
    expect_true(file.exists(out_pdf))

  }

}

}

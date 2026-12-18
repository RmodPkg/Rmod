# +++++++++++++++++++++++ knitr engine for Rmod chunks +++++++++++++++++++++++ #
#
# Registers a custom knitr engine so that
#
#   ```{rmod}
#   preproc:
#     Y@x@s = Y@x(X1@s, X2@s, X3@s) | @s = 0, [tt], [tt+1] | @x = , _X1, _X2
#   ```
#
# chunks in vignettes/articles are syntax-highlighted instead of being run
# through R's parser. The engine is registered from .onLoad() in aaa.R.
#
# WHY A SEPARATE ENGINE
# ---------------------
# pkgdown highlights `{r}` chunks with the downlit package, which tokenizes
# code by literally running it through R's own parser. Rmod is *not* valid R
# (colon-terminated block headings, bare `@x` outside slot position, ...), so
# any snippet that isn't coincidentally also legal R makes the parser throw
# partway through and downlit's highlighting falls apart from there on.
#
# Chunks tagged `rmod` are never handed to downlit: downlit only rewrites
# <pre> tags carrying class "sourceCode r", and ours carry "rmod sourceCode".
#
# The tokenizer below is a linear scanner, not a parser: at every position it
# asks "which token pattern matches here?", tags that span and moves on. It
# can never fail or desync the way a real parser can, which is exactly the
# property needed for a language that is "R-like but not R".
#
# OUTPUT AND THEMING
# ------------------
# The emitted markup uses the same class names / macro names that pandoc's
# skylighting and downlit's classes_pandoc() produce (kw, cf, fu, va, st,
# co, cn, fl, op), so Rmod chunks pick up whatever highlight theme the
# surrounding document already uses -- solarized on the pkgdown site, the
# pinp.cls palette in the PDF vignettes -- with no extra configuration.
#
# There is one catch. pandoc only emits its highlighting *definitions* (the
# `code span.kw{...}` stylesheet in HTML, the \usepackage{fancyvrb} +
# Shaded/Highlighting/*Tok preamble in LaTeX) when it has actually highlighted
# a real code block. Our output is a RawBlock, not a CodeBlock, so a document
# containing *only* `{rmod}` chunks would get no definitions at all: unstyled
# HTML, and a hard "Environment Shaded undefined" LaTeX error.
#
# The engine therefore emits its own fallback definitions once per document:
#
#   * HTML  -- a <style> block wrapped in `@layer rmod-fallback { ... }`.
#     Layered rules always lose to unlayered ones regardless of specificity or
#     source order, so this silently yields to pandoc's own stylesheet and to
#     pkgdown's theme, and only bites when neither exists. Browsers that do
#     not understand @layer drop the block entirely.
#
#   * LaTeX -- \providecommand'd *Tok macros (no-ops when pandoc or pinp.cls
#     already defined them, so the host palette wins) plus our own
#     RmodShaded / RmodHighlighting environments. See rmod_latex_preamble()
#     for the details; \usepackage is deliberately not used because the block
#     lands in the document body, not the preamble.
#
# EXECUTION
# ---------
# By default the engine only *displays* highlighted source; it does not
# execute anything (Rmod isn't R, so eval = TRUE would just error via base R).
# To show chunk output too, pass a runner via the chunk option engine.opts:
#
#   ```{rmod, engine.opts = list(run = function(code) my_runner(code))}
#
# Supported chunk options: echo (incl. numeric line selection), eval, include,
# results = "hide". Not supported: class.source, attr.source, collapse.


# 1. token patterns ------------------------------------------------------
# Ordered list of (css_class, regex). First match wins, mirroring how the
# VS Code TextMate grammar's pattern list works. class = NA means "don't wrap"
# (plain text) -- used for whitespace and the catch-all.
#
# Regexes are matched with perl = TRUE, anchored with ^ against the remaining
# unconsumed text.

rmod_block_kw_regex = function() {
  kw = c(Rmod_block_keywords() %+% ":", "end(?![\\w.])")
  return(paste0("^(", paste(kw, collapse = "|"), ")"))
}

rmod_patterns = list(

  # roxygen / regular comments
  list(class = "co", regex = "^#'.*"),
  list(class = "co", regex = "^#.*"),

  # raw strings: r"(...)", r"[...]", r"{...}"  (and single-quote variants)
  list(class = "st", regex = '^[rR]"(-*)\\[[\\s\\S]*?\\]\\1"'),
  list(class = "st", regex = "^[rR]'(-*)\\[[\\s\\S]*?\\]\\1'"),
  list(class = "st", regex = '^[rR]"(-*)\\{[\\s\\S]*?\\}\\1"'),
  list(class = "st", regex = "^[rR]'(-*)\\{[\\s\\S]*?\\}\\1'"),
  list(class = "st", regex = '^[rR]"(-*)\\([\\s\\S]*?\\)\\1"'),
  list(class = "st", regex = "^[rR]'(-*)\\([\\s\\S]*?\\)\\1'"),

  # regular strings
  list(class = "st", regex = '^"([^"\\\\]|\\\\.)*"'),
  list(class = "st", regex = "^'([^'\\\\]|\\\\.)*'"),

  # constants
  list(class = "cn", regex = "^\\b(TRUE|FALSE|NULL|NA|NA_integer_|NA_real_|NA_complex_|NA_character_|Inf|NaN)\\b"),
  list(class = "cn", regex = "^\\b(pi|letters|LETTERS|month\\.abb|month\\.name)\\b"),

  # numbers (hex/decimal, integer/float/imaginary -- collapsed to one class)
  list(class = "fl", regex = "^\\b0[xX][0-9a-fA-F]+[Li]?\\b"),
  list(class = "fl", regex = "^\\b[0-9]+\\.?[0-9]*(?:[eE][+-]?[0-9]+)?[iL]?\\b"),
  list(class = "fl", regex = "^\\.[0-9]+(?:[eE][+-]?[0-9]+)?[iL]?\\b"),

  # R control-flow / function keyword
  list(class = "cf", regex = "^\\b(if|else|for|while|repeat|break|next|return|in)\\b"),
  list(class = "kw", regex = "^\\bfunction\\b"),

  # `@` (pre-processor slots/macros) treated as operator
  list(class = "op", regex = "^@"),

  # Rmod pre-processor escape sequences (\n, \s, \,, \=, \:) treated as operator
  list(class = "op", regex = "^\\\\([ns,=:])"),

  # operators (assignment, comparison, logical, arithmetic, pipe, %op%, accessors)
  list(class = "op", regex = "^(<<-|->>|<-|->|:=|\\|>|==|!=|<=|>=|&&|\\|\\||%[^%\\s]*%|:::?|[-+*/^!&|<>=~:$])"),

  # punctuation / brackets
  list(class = "op", regex = "^(\\(|\\)|\\[\\[|\\]\\]|\\[|\\]|\\{|\\}|,|;)"),

  # function calls vs. plain identifiers
  list(class = "fu", regex = "^([a-zA-Z._][\\w.]*|`[^`]+`)(?=\\s*\\()"),
  list(class = "va", regex = "^([a-zA-Z._][\\w.]*|`[^`]+`)"),

  # whitespace (unstyled) and fallback catch-all (single char, unstyled)
  list(class = NA, regex = "^[ \\t]+"),
  list(class = NA, regex = "^\\n"),
  list(class = NA, regex = "^.")
)

# 2. tokenizer -----------------------------------------------------------

# Tokenize a block of Rmod code into a list of (class, text) pairs.
#
# The scan is single-pass and left-to-right. `at_line_start` is carried along
# rather than recomputed by walking backwards from every position, which keeps
# the whole thing linear in the length of the code.
rmod_tokenize = function(code) {

  n      = nchar(code)
  tokens = vector("list", n)
  ntok   = 0L
  pos    = 1L

  kwregex   = rmod_block_kw_regex()
  linestart = TRUE

  while (pos <= n) {

    rest = substring(code, pos)

    # block headings ("model:", "preproc:", ..., "end") only count when they
    # open a line, ignoring leading horizontal whitespace
    tok = NULL
    if (linestart) {
      mm = regexpr(kwregex, rest, perl = TRUE)
      if (mm[1] == 1L) tok = list(class = "fu", text = substr(rest, 1L, attr(mm, "match.length")))
    }

    if (is.null(tok)) {
      for (p in rmod_patterns) {
        mm = regexpr(p$regex, rest, perl = TRUE)
        if (mm[1] == 1L) {
          txt = substr(rest, 1L, attr(mm, "match.length"))
          cls = p$class
          tok = list(class = cls, text = txt)
          break
        }
      }
    }

    if (is.null(tok)) {
      # unreachable (the catch-all always matches one character) but guards
      # against an infinite loop should the pattern list ever be edited
      tok = list(class = NA, text = substr(rest, 1L, 1L))
    }

    ntok = ntok + 1L
    tokens[[ntok]] = tok
    pos = pos + nchar(tok$text)

    # next position opens a line if we just consumed a newline, or if we are
    # still only skipping indentation after one
    last = substr(tok$text, nchar(tok$text), nchar(tok$text))
    if (last == "\n") {
      linestart = TRUE
    } else if (!(linestart && grepl("^[ \t]+$", tok$text))) {
      linestart = FALSE
    }
  }

  return(tokens[seq_len(ntok)])
}

# 3. escaping ------------------------------------------------------------

# HTML-escape a string (just the characters that matter inside <pre><code>).
rmod_html_escape = function(x) {
  x = gsub("&", "&amp;", x, fixed = TRUE)
  x = gsub("<", "&lt;",  x, fixed = TRUE)
  x = gsub(">", "&gt;",  x, fixed = TRUE)
  return(x)
}

# LaTeX-escape a string.
#
# NOTE: the escaping is deliberately "complete" rather than minimal. Inside
# fancyvrb's Highlighting environment (commandchars=\\\{\}) only \ { } are
# actually special, so escaping $ ^ _ % ~ # & < > | as text macros is
# redundant there. It is *not* redundant in the plain-LaTeX fallback
# environment used when fancyvrb is unavailable (see rmod_latex_preamble()):
# escaping everything is what lets the very same emitted body be valid in both
# environments. Do not "simplify" this.
rmod_latex_escape = function(x) {
  x = gsub("\\", "\1BSLASH\1",       x, fixed = TRUE)
  x = gsub("{",  "\\{",              x, fixed = TRUE)
  x = gsub("}",  "\\}",              x, fixed = TRUE)
  x = gsub("\1BSLASH\1", "\\textbackslash{}", x, fixed = TRUE)
  x = gsub("$",  "\\$",              x, fixed = TRUE)
  x = gsub("^",  "\\^{}",            x, fixed = TRUE)
  x = gsub("_",  "\\_",              x, fixed = TRUE)
  x = gsub("%",  "\\%",              x, fixed = TRUE)
  x = gsub("~",  "\\textasciitilde{}", x, fixed = TRUE)
  x = gsub("#",  "\\#",              x, fixed = TRUE)
  x = gsub("&",  "\\&",              x, fixed = TRUE)
  x = gsub("<",  "\\textless{}",     x, fixed = TRUE)
  x = gsub(">",  "\\textgreater{}",  x, fixed = TRUE)
  x = gsub("|",  "\\textbar{}",      x, fixed = TRUE)
  return(x)
}

# 4. fallback definitions, emitted once per document ---------------------

# Pandoc/skylighting "tango"-equivalent colours for the classes we emit. Only
# used when the surrounding document provides nothing better.
rmod_fallback_colors = function() {
  return(c(
    co = "#8f5902", # comment
    st = "#4e9a06", # string
    cn = "#880000", # constant
    fl = "#0000cf", # number
    cf = "#204a87", # control flow
    kw = "#204a87", # keyword
    op = "#ce5c00", # operator
    fu = "#000000", # function
    va = "#000000"  # variable
  ))
}

# HTML fallback stylesheet.
#
# Wrapped in a cascade layer: layered rules lose to unlayered rules no matter
# their specificity or source order, so pandoc's own <head> stylesheet and
# pkgdown's theme both override this without a fight, and it only takes effect
# in a document that has no highlighting definitions at all.
rmod_html_preamble = function() {

  cols  = rmod_fallback_colors()
  bold  = c("cf", "kw", "cn")
  ital  = c("co")

  rules = vapply(names(cols), function(cl) {
    decl = paste0("color: ", cols[[cl]], ";")
    if (cl %in% bold) decl = paste0(decl, " font-weight: bold;")
    if (cl %in% ital) decl = paste0(decl, " font-style: italic;")
    return(paste0("  code span.", cl, " { ", decl, " }"))
  }, character(1))

  return(paste0(
    "<style>\n@layer rmod-fallback {\n",
    paste(rules, collapse = "\n"),
    "\n}\n</style>\n"
  ))
}

# LaTeX fallback definitions.
#
# Constraints this has to work under:
#
#   * The block lands in the document *body*, so \usepackage is illegal. Only
#     \providecommand / \newcommand / \newenvironment /
#     \DefineVerbatimEnvironment are available.
#   * xcolor is guaranteed (pandoc's default latex template loads it
#     unconditionally, and so does pinp.cls), so \textcolor is always safe.
#   * fancyvrb is NOT guaranteed: pandoc only loads it together with its
#     highlighting macros, i.e. only if the document contains a real
#     highlighted code block.
#
# Hence:
#
#   * \providecommand for the *Tok macros. When pandoc or pinp.cls already
#     defined them ours are no-ops and the host's palette wins, so `{rmod}`
#     chunks come out the same colour as neighbouring `{r}` chunks.
#     \newcommand would have thrown "already defined".
#   * A verbatim environment of our own rather than an alias for pandoc's
#     Highlighting: fancyvrb scans for a *literal* \end{Highlighting}, so
#     wrapping that environment inside another one breaks it.
#   * Shaded, by contrast, is an ordinary environment in both pandoc ({}{})
#     and pinp.cls (an mdframed box), so aliasing it is safe -- that is what
#     gives Rmod chunks the same frame as R chunks in the PDF vignettes.
#   * When fancyvrb is missing we fall back to \obeylines + \@vobeyspaces,
#     which preserves newlines and runs of spaces with no package at all.
#     Because rmod_latex_escape() escapes everything, the emitted body is
#     byte-identical in both branches. The fallback takes a dummy optional
#     argument so that it swallows the "[]" that fancyvrb's variant needs.
#
# The whole block is wrapped in a \ifcsname self-guard, so emitting it more
# than once in a document is a no-op rather than a fatal
# "Command \RmodShaded already defined". That is not merely belt and braces:
# rmod_preamble_once() cannot reliably fire only once per document (see
# there), and a document assembled from several children that each contain
# `{rmod}` chunks really does receive several copies.
#
# Two details of the guard matter:
#
#   * \ifcsname, not \@ifundefined. \@ifundefined{X} has the classic side
#     effect of globally making \X mean \relax, which would both poison the
#     foreign names we test for (Shaded, DefineVerbatimEnvironment) and
#     survive a scope exit. \ifcsname has no side effect and is available on
#     every engine we care about.
#   * \let, not \global\let, so the guard flag and the definitions it guards
#     share one scope lifetime. Were the flag global and a block ever landed
#     inside a TeX group, the environments would die at group end while the
#     flag survived, and the next \begin{RmodShaded} would be undefined.
rmod_latex_preamble = function() {

  cols = rmod_fallback_colors()

  torgb = function(hex) {
    v = strtoi(substring(hex, c(2, 4, 6), c(3, 5, 7)), 16L) / 255
    return(sprintf("%.2f,%.2f,%.2f", v[1], v[2], v[3]))
  }

  macro = function(name, cl, bold = FALSE, ital = FALSE) {
    body = sprintf("\\textcolor[rgb]{%s}{#1}", torgb(cols[[cl]]))
    if (bold) body = sprintf("\\textcolor[rgb]{%s}{\\textbf{#1}}", torgb(cols[[cl]]))
    if (ital) body = sprintf("\\textcolor[rgb]{%s}{\\textit{#1}}", torgb(cols[[cl]]))
    return(sprintf("\\providecommand{\\%s}[1]{%s}", name, body))
  }

  defs = c(
    "\\makeatletter",
    "\\ifcsname RmodDefsLoaded\\endcsname\\else",
    "\\let\\RmodDefsLoaded\\@empty",
    macro("CommentTok",     "co", ital = TRUE),
    macro("StringTok",      "st"),
    macro("ConstantTok",    "cn", bold = TRUE),
    macro("FloatTok",       "fl"),
    macro("ControlFlowTok", "cf", bold = TRUE),
    macro("KeywordTok",     "kw", bold = TRUE),
    macro("OperatorTok",    "op"),
    macro("FunctionTok",    "fu"),
    macro("VariableTok",    "va"),
    "\\providecommand{\\NormalTok}[1]{#1}",
    "\\providecommand{\\ErrorTok}[1]{\\textcolor[rgb]{1.00,0.00,0.00}{\\textbf{#1}}}",
    "\\ifcsname DefineVerbatimEnvironment\\endcsname",
    "  \\DefineVerbatimEnvironment{RmodHighlighting}{Verbatim}{commandchars=\\\\\\{\\}}%",
    "\\else",
    "  \\newenvironment{RmodHighlighting}[1][]%",
    "    {\\par\\begingroup\\ttfamily\\parindent\\z@\\parskip\\z@\\obeylines\\@vobeyspaces\\frenchspacing}%",
    "    {\\endgroup\\par}%",
    "\\fi",
    "\\ifcsname Shaded\\endcsname",
    "  \\newenvironment{RmodShaded}{\\Shaded}{\\endShaded}%",
    "\\else",
    "  \\newenvironment{RmodShaded}{}{}%",
    "\\fi",
    "\\fi",
    "\\makeatother"
  )

  return(paste0(paste(defs, collapse = "\n"), "\n"))
}

# Emit the fallback definitions, at most once per knitting scope.
#
# This is a de-duplication optimisation, NOT a correctness guarantee, and the
# distinction matters.
#
# The flag lives in knitr::opts_knit, but knit() snapshots and restores
# opts_knit around *every child document* as well as around the top-level one:
#
#     if (child_mode()) {
#       ...
#       optk = opts_knit$get()
#       on.exit(opts_knit$restore(optk), add = TRUE)
#
# so a flag set inside a child is rolled back when that child finishes. A
# document assembled from several children that each contain `{rmod}` chunks
# (inst/pdfs/web_get_started_pdf.Rmd is exactly that) therefore emits the
# definitions once per such child.
#
# That is fine, because both backends tolerate repetition: the LaTeX block is
# wrapped in a \ifcsname self-guard (see rmod_latex_preamble()), and repeated
# <style> blocks carrying identical rules in the same cascade layer have no
# effect in HTML.
#
# There is deliberately no attempt to derive a "true" per-document key. knitr
# exposes no stable top-level document identity from inside a child --
# current_input() reads knit_concord, which knit() likewise snapshots and
# restores per child -- so any such scheme would rest on internals.
rmod_preamble_once = function(latex) {
  if (isTRUE(knitr::opts_knit$get("rmod.preamble.emitted"))) return("")
  knitr::opts_knit$set(rmod.preamble.emitted = TRUE)
  if (latex) return(rmod_latex_preamble())
  return(rmod_html_preamble())
}

# 5. renderers -----------------------------------------------------------

# Render Rmod source to a highlighted HTML block.
#
# The block is wrapped in <div class="sourceCode" id="..."> exactly like pandoc
# wraps `{r}` chunks. That wrapper is not cosmetic:
#
#   * bslib/pkgdown's `div>div>pre` rule (full-bleed negative margins and
#     horizontal padding) only matches a <pre> that is two divs deep, so an
#     unwrapped block is inset differently from every neighbouring {r} chunk;
#   * pkgdown.js does $("div.sourceCode").addClass("hasCopyButton"), so an
#     unwrapped block silently loses the "copy to clipboard" button.
#
# downlit is unaffected: it only rewrites <pre> carrying class "sourceCode r",
# and ours is "rmod sourceCode", so the contents are left alone.
#
# `id` is derived from the chunk label by the caller, so it is deterministic
# and reproducible across sessions.
rmod_highlight = function(code, id = NULL) {

  tokens = rmod_tokenize(code)

  pieces = vapply(tokens, function(tok) {
    escaped = rmod_html_escape(tok$text)
    if (is.na(tok$class)) return(escaped)
    return(sprintf("<span class=\"%s\">%s</span>", tok$class, escaped))
  }, character(1))

  open = if (is.null(id)) "<div class=\"sourceCode\">" else sprintf("<div class=\"sourceCode\" id=\"%s\">", id)

  return(paste0(
    open,
    "<pre class=\"rmod sourceCode\"><code class=\"rmod sourceCode\">",
    paste(pieces, collapse = ""),
    "</code></pre></div>"
  ))
}

# class -> pandoc LaTeX macro. Kept next to rmod_fallback_colors() so the two
# never drift apart.
rmod_latex_macro = function(class) {
  return(switch(class,
    "co" = "\\CommentTok{%s}",
    "st" = "\\StringTok{%s}",
    "cn" = "\\ConstantTok{%s}",
    "fl" = "\\FloatTok{%s}",
    "cf" = "\\ControlFlowTok{%s}",
    "kw" = "\\KeywordTok{%s}",
    "op" = "\\OperatorTok{%s}",
    "fu" = "\\FunctionTok{%s}",
    "va" = "\\VariableTok{%s}",
    "\\NormalTok{%s}"
  ))
}

# Wrap already-escaped, macro-tagged text in our shaded verbatim environment.
rmod_latex_block = function(body) {
  return(paste0(
    "\\begin{RmodShaded}\n\\begin{RmodHighlighting}[]\n",
    body,
    "\n\\end{RmodHighlighting}\n\\end{RmodShaded}\n"
  ))
}

# Render Rmod source to a highlighted LaTeX block.
#
# Deliberately asymmetric with rmod_highlight(): there is no LaTeX analogue of
# the div.sourceCode wrapper or of the HTML id, because nothing in the PDF
# pipeline consumes them.
rmod_highlight_latex = function(code) {

  tokens = rmod_tokenize(code)

  pieces = vapply(tokens, function(tok) {

    escaped = rmod_latex_escape(tok$text)
    if (is.na(tok$class)) return(escaped)

    macro = rmod_latex_macro(tok$class)

    # a macro must not span a line break inside the verbatim environment, so
    # multi-line tokens (block comments, multi-line strings) are wrapped line
    # by line
    if (!grepl("\n", escaped, fixed = TRUE)) return(sprintf(macro, escaped))

    lines        = strsplit(escaped, "\n", fixed = TRUE)[[1]]
    has_trailing = substr(escaped, nchar(escaped), nchar(escaped)) == "\n"
    formatted    = vapply(lines, function(l) if (nzchar(l)) sprintf(macro, l) else "", character(1))
    res          = paste(formatted, collapse = "\n")
    if (has_trailing) res = paste0(res, "\n")
    return(res)

  }, character(1))

  return(rmod_latex_block(paste(pieces, collapse = "")))
}

# Render chunk output (from a user-supplied runner) in the same style as the
# source block, so HTML and PDF stay in step.
rmod_output_block = function(text, ok, latex) {

  if (latex) {
    macro = if (ok) "\\NormalTok{%s}" else "\\ErrorTok{%s}"
    lines = strsplit(rmod_latex_escape(text), "\n", fixed = TRUE)[[1]]
    body  = paste(vapply(lines, function(l) if (nzchar(l)) sprintf(macro, l) else "", character(1)), collapse = "\n")
    return(paste0("\n", rmod_latex_block(body)))
  }

  cls = if (ok) "output" else "error"
  return(sprintf("\n<pre class=\"%s\"><code>%s</code></pre>", cls, rmod_html_escape(text)))
}

# 6. the engine ----------------------------------------------------------

# knitr engine for ```{rmod} chunks. Registered from .onLoad() in aaa.R.
rmod_engine = function(options) {

  # include = FALSE suppresses everything, source and output alike
  if (isFALSE(options$include)) return(knitr::asis_output(""))

  is_latex = knitr::is_latex_output()

  # echo may be FALSE, TRUE, or a numeric vector selecting/dropping lines
  echo = options$echo
  code = options$code
  if (is.numeric(echo)) code = code[echo]
  show_source = !isFALSE(echo) && length(code) > 0L

  code_all = paste(options$code, collapse = "\n")
  code_out = paste(code, collapse = "\n")

  source_out = ""
  if (show_source) {
    source_out = if (is_latex) {
      rmod_highlight_latex(code_out)
    } else {
      rmod_highlight(code_out, id = rmod_chunk_id(options$label))
    }
  }

  # optional execution via engine.opts = list(run = <function>)
  output_out = ""
  run = options$engine.opts$run
  if (!isFALSE(options$eval) && is.function(run)) {
    result = tryCatch(
      list(ok = TRUE, value = run(code_all)),
      error = function(e) list(ok = FALSE, value = conditionMessage(e))
    )
    if (!identical(options$results, "hide")) {
      text       = paste(utils::capture.output(print(result$value)), collapse = "\n")
      output_out = rmod_output_block(text, result$ok, is_latex)
    }
  }

  if (!nzchar(source_out) && !nzchar(output_out)) return(knitr::asis_output(""))

  preamble = rmod_preamble_once(is_latex)

  out = if (is_latex) {
    # raw latex, so pandoc preserves the newlines and whitespace verbatim
    paste0("```{=latex}\n", preamble, source_out, output_out, "```\n")
  } else {
    paste0(preamble, source_out, output_out)
  }

  return(knitr::asis_output(out))
}

# Deterministic, reproducible HTML id for a chunk. knitr guarantees chunk
# labels are unique within a document (auto-generating "unnamed-chunk-N" where
# the user gave none), so no counter state is needed.
rmod_chunk_id = function(label) {
  if (is.null(label) || !nzchar(label)) return(NULL)
  return(paste0("rmod-", gsub("[^A-Za-z0-9_-]", "-", label)))
}

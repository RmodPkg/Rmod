# AGENTS.md - Development Guide for Coding Agents

This document provides essential information for agentic coding assistants working in the Rmod repository.

## Project Overview

**Rmod** is an R package for solving dynamic deterministic models in discrete time, primarily focused on economic models. It compiles model specification files (`.Rmod` files) into efficient R and/or C++ code to solve dynamic transition paths.

- **Language**: R (>= 4.5.0) with C++ (C++17+) code generation
- **Build System**: R package standard with devtools workflow
- **Documentation**: roxygen2 (7.3.3), pkgdown
- **Testing**: tinytest
- **Current Coverage**: 89.94% (as of 2026-12-21)

## Human Review and AI Policy

**This is NOT a "vibe-coded" project.** Rmod is developed and maintained by human programmers, and AI assistants are tools that support that work.

- **All AI-generated code that is part of the R package must be reviewed by a human programmer before it is accepted.** This covers `R/`, `inst/` (including the C++ templates in `inst/resources/`), tests, roxygen documentation, `man/`, `vignettes/` and `NEWS.md`.
- Keep changes small and easy to review. Explain what you changed and why, and flag any assumptions or uncertainties.
- Do not make sweeping refactors or unrequested changes to package code.
- Never present generated code as verified. Passing tests does not replace human review.
- **Relaxed rule for support code** that is not part of the package's core functionality:
  - Everything in `/sugar` (editor support for nano, notepad++, vim and vscode, plus AI skills). It is excluded from the package build via `.Rbuildignore`.
  - The knitr engine (`R/knitr_engine.R`), which only provides syntax highlighting of `{rmod}` chunks in vignettes and articles. It is still built and shipped with the package, so the relaxed rule is a policy choice about review effort, not a build exclusion.

  AI-generated code here may be used with lighter review. It must not affect model parsing, code generation or solving. Human review is still encouraged.

## Build, Test, and Lint Commands

### Package Development
```r
# Install package
devtools::install()

# Load package for development
devtools::load_all()

# Run all tests
tinytest::test_all()

# Run a single test file
tinytest::run_test_file("inst/tinytest/test_compileRmod.R")

# Check package (comprehensive validation)
devtools::check()

# Generate documentation
devtools::document()

# Code coverage report
covr::report()

# Build pkgdown site
devtools::build_readme()
pkgdown::build_site()
```

### Linting
```r
# Lint entire package
lintr::lint_package()

# Lint specific file
lintr::lint("R/compileRmod.R")
```

### Testing Notes
- Uses `tinytest` test suite
- Test files located in `inst/tinytest/test_*.R`
- Helper functions in `inst/tinytest/helper.R`
- Tests use external Rmod files from `~/Rmods` directory
- Some tests are skipped during coverage runs or only run in this case (by checking `Sys.getenv("R_COVR")`)
- Use `expect_silent()` for integration tests that compile and run models

## Code Style Guidelines

### Assignment Operator
**IMPORTANT**: Always use `=` for assignment, NEVER use `<-`
```r
# Correct
x = 10
data = list(a = 1, b = 2)

# Incorrect
x <- 10
data <- list(a = 1, b = 2)
```

### Naming Conventions
- Moving towards `snake_case` for functions and variables, at least for internal objects
- Pragmatic rule for argument and variable names:
  - Use `snake_case` where a verb (or participle) meets a noun or qualifier: `print_info`, `no_install`, `use_cache`, `use_logs`, `fill_after`
  - Keep compound nouns joined: `starttime`, `shocklist`, `maxiter`, `finalss`
  - In case of doubt, choose the shorter form
- Currently mixed (some flat case, some camelCase for legacy reasons)
- Avoid camelCase except for names with capitalized words (Deriv, Rmod, R)
- Examples: `compileRmod()`, `readRmodobj()`, `writeRmodobj()`

### List Access
Use defensive list access with `[["x"]]` for reading, `$x` for writing:
```r
# Reading - use [["x"]] to avoid partial matching bugs
value = mylist[["element"]]

# Writing - use $x for compactness
mylist$element = value
```

### Return Statements
Use explicit `return()` except for trivial one-line functions:
```r
# Correct
calculate_sum = function(a, b) {
  result = a + b
  return(result)
}

# Acceptable for trivial functions
simple_add = function(a, b) a + b
```

### Indentation and Formatting
- **2 spaces** for indentation (no tabs)
- Line length: **170 characters** maximum
- Auto-append newline at end of files
- Strip trailing whitespace
- Trailing commas allowed in function calls/definitions
- Compound semicolons allowed (multiple statements per line)

### Imports
- Minimize external dependencies (prefer base R over tidyverse)
- Use `::` notation for external package functions: `Deriv::Deriv()`, `cli::cli_text()`
- Import required packages in DESCRIPTION (Imports: Deriv, cli)

### Types and Documentation
- Use roxygen2 comments (`#'`) for all exported functions
- Document parameters with `@param`, return values with `@returns`
- Include `@examples` for user-facing functions
- Use `@export` for public API functions
- Specify types in parameter descriptions

Example:
```r
#' @title Compiles an Rmod model file to executable R-code
#'
#' @param filename Name and location of an Rmod-file
#' @param run Directly run generated R-code? (default = `TRUE`)
#' @param cpp Generate C++ code? (default = `FALSE`)
#'
#' @returns An Rmod-object (invisibly)
#'
#' @examples
#' compileRmod("~/models/rbc.Rmod")
#'
#' @export
compileRmod = function(filename, run = TRUE, cpp = FALSE) {
  # implementation
}
```

### Error Handling
The package uses a custom error handling system with typed errors:

**Error Types**: `"input"`, `"preproc"`, `"syntax"`, `"grammar"`, `"logic"`

**Three error patterns**:
1. With positions and error count:
   ```r
   Rmoderr(str_code, str_err, pos1, pos2, orig_info, errortype = "syntax")
   cli::cli_alert_danger("{n} error{?s} found in ... block.")
   stop0(errortype)
   ```

2. With positions only:
   ```r
   Rmoderr(str_code, str_err, pos1, pos2, errortype = "grammar")
   stop0(errortype)
   ```

3. Simple error message:
   ```r
   stoperr("logic", "Invalid model specification")
   ```

**Important**: Only user-facing errors use custom handlers. Development/internal errors use base `stop()`.

### Comments
- Use `#` for inline comments
- Use `# +++++ section name +++++` for file headers
- Commented-out code is allowed (lintr disabled for this)
- Use descriptive comments for complex logic

### C++ Code Style
C++ code follows Google style with modifications (`.clang-format`):
- **No comment reflowing** (preserves manual formatting)
- **No include sorting** (preserves manual order)
- **No column limit** (unlimited line length)

Format C++ code:
```bash
clang-format -i inst/resources/*.cpp inst/resources/*.h
```

## Project Structure

```
Rmod/
├── R/                    # R source code (25 files)
│   ├── compileRmod.R     # Main compilation entry point
│   ├── modparse.R        # Model parsing
│   ├── gencode.R         # Code generation
│   ├── preproc.R         # Preprocessor
│   ├── error_handling.R  # Error handling utilities
│   ├── knitr_engine.R    # knitr engine for {rmod} chunks (relaxed AI review)
│   └── ...
├── inst/
│   ├── examples/         # Example .Rmod files
│   ├── resources/        # C++ template files
│   ├── manual/           # Extended documentation
│   └── tinytest/         # Test files
├── sugar/                # Editor syntax support and AI skills (relaxed AI review; not in R build)
├── tests/                # Hook file for tests
├── man/                  # Generated documentation
└── vignettes/            # Package vignettes
```

## Key Development Notes

- **Philosophy**: Minimize dependencies, prefer base R for maintainability
- **Status**: Development version (0.2.0), not yet on CRAN or GitHub
- **Test Coverage Goal**: Maintain above 85%
- **Documentation**: README.Rmd → README.md (regenerate with `knitr`)

## Common Workflows

### Adding a New Feature
1. Write tests first in `inst/tinytest/test_*.R`
2. Implement feature in appropriate `R/*.R` file
3. Add roxygen documentation
4. Run `devtools::document()` to update `man/` files
5. Run `tinytest::run_test_file()` to verify tests pass
6. Run `devtools::check()` for comprehensive validation
7. Update `NEWS.md` if version bump

### Fixing a Bug
1. Add regression test in appropriate `inst/tinytest/test_*.R` file
2. Fix bug in source
3. Verify test passes with `tinytest::run_test_file()`
4. Run full test suite with `tinytest::test_all()`
5. Check coverage doesn't decrease: `covr::package_coverage()`

### Modifying C++ Templates
1. Edit files in `inst/resources/`
2. Test with `compileRmod(..., cpp = TRUE)` on example models
3. Format with `clang-format -i inst/resources/*.cpp inst/resources/*.h`
4. Ensure C++17 compatibility

### Working with .Rmod Files
- Examples in `inst/examples/`: `rbc_nolab.Rmod`, `rbc.Rmod`, etc.
- Test files in `~/Rmods/` (not in package)
- Blocks: `model:`, `func:`, `preproc:`, `calib:`, `run:`, `option:`

## Important Reminders

- NEVER use `<-` for assignment (use `=`)
- ALWAYS use defensive list access `[["x"]]` for reading
- ALWAYS include explicit `return()` statements (except trivial functions)
- Test both R and C++ code paths when modifying compilation
- Update roxygen docs when changing function signatures
- Maintain code coverage above 85%
- Use custom error handlers for user errors, base `stop()` for internal errors
- All AI-generated package code must be reviewed by a human (see "Human Review and AI Policy"). The rule is relaxed for support code: `/sugar` and `R/knitr_engine.R`
- **NEVER commit changes unless explicitly asked to do so by the user**

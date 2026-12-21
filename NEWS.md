# Rmod 0.3.1

* Bug fix release.
  - fixed bug when comparing package version numbers
  - tied precompiled header and static library to installed Rcpp(Eigen) versions

# Rmod 0.3.0

* First public release.
  - Improved support for multidimensional variables
  - Reduce functions `sum_i()`, `prod_i()`, `mean_i()`, and `count_i()` for multidimensional variables
  - Consistent run-time error handling behavior
  - Run-time conditions with respect to time index
  - Documentation (pkgdown, vignettes)
  - More Rmod sugar (skill, knitr plug-in for {rmod} code chunks)
  - Extensive test suites
  - `importmod()` can now evaluate Dynare macros
  - Structure of the linearized dynamic system (Blanchard-Kahn check) is analyzed once at compile time and stored in `Rmodctrl$dynsolve$lin`, internal `linsys()` evaluates the linearized system at arbitrary values
  - Parametric distribution functions (C++ versions via boost)
  - Handle integral expressions
  - Bug fixing

# Rmod 0.2.0

* Second development version. Refinement of language structure.
  - Slight change of Rmod grammar and syntax (more extensive use of the R parser)
  - Fundamental support for multidimensional variables of arbitrary dimensions
  - Improved documentation and custom error handling
  - Import from/export to Dynare
  - Rmod sugar (syntax highlighting, VS Code extension)
  - Bug fixing
 
# Rmod 0.1.0

* First development version.
  - Basic functionality
  - Symbolic and automatic differentiation
  - Inverted calibration system and calibration targets
  - Automatic partitioning of calibration into sequential subsystems
  - Compile Rmod files to C++
  - Build model packages
  - Pre-processor with macro functions
  - Occasionally binding constraints [EXPERIMENTAL]
  - Stochastic shocks via extended path

#' An environment that collects all whitelisted functions for Rmod
#'
#' @description
#' This environment holds the names of all functions that are allowed in an Rmod model block.
#' User-defined functions (`func` block) are automatically allowed.
#' However, if a user wants to use an existing external function, it has to be added to `Rmod_allowed_funcs` first.
#'
#' @details
#' To add an existing function, e.g. `f = function(x) x^3`, add the following to the `prerun` block:
#'
#' ```
#' e = Rmod::Rmod_allowed_funcs
#' e[["f"]] = TRUE
#' ```
#' `e` is just a temporary reference name and could be anything.
#' If a function has a different name in R and C++, the C++ name has to be passed as `"cpp"` attribute.
#' For example, the corresponding function to R's `is.finite` is `std::isfinite` in C++. If this had not already been added to Rmod,
#' a user could use
#'
#' ```
#' e = Rmod::Rmod_allowed_funcs
#' e[["is.finite"]] = structure(TRUE, "cpp" = "std::isfinite")
#' ```
#'
#' If Rmod has to take the derivative of `f(x)` w.r.t. `x`, and `f` is not a composite of R functions for which a derivative rule (`Deriv::drule`) exists, one should also provide the corresponding derivative rule.
#'
#' ```
#' e = Deriv::drule
#' e[["f"]] = alist(x = 3 * x^2)
#' ```
#'
#' Derivative rules registered in `Deriv::drule` are also automatically used for automatic differentiation in R
#' (`deriv_type = "AD"` / `deriv_type_calib = "AD"` via the `dual` package).
#' Note that automatic differentiation in C++ still requires a corresponding C++ overload.
#'
#' If `f` lives in the namespace of an R package, say `mypak`, then first attach the package's namespace using `library(mypak)`.
#' Trying to use `e[["mypak::f"]] = ...` will not work.
#'
#' @usage NULL
#' @format NULL
#' @keywords internal
#' @export

# nocov start
Rmod_allowed_funcs = new.env()

Rmod_allowed_funcs[["is.finite"]] = structure(TRUE, cpp = "std::isfinite")

Rmod_allowed_funcs[["log"]] = TRUE
Rmod_allowed_funcs[["log1p"]] = TRUE
Rmod_allowed_funcs[["log10"]] = TRUE
Rmod_allowed_funcs[["log2"]] = TRUE
Rmod_allowed_funcs[["exp"]] = TRUE
Rmod_allowed_funcs[["sqrt"]] = TRUE
Rmod_allowed_funcs[["tan"]] = TRUE
Rmod_allowed_funcs[["cos"]] = TRUE
Rmod_allowed_funcs[["sin"]] = TRUE

Rmod_allowed_funcs[["gamma"]] = structure(TRUE, cpp = "Rmod::gamma") # glibc's ::gamma() is the log-gamma function

# distribution functions (C++ versions in inst/resources/distributions.h, supported arguments in Rmod_distr_sigs)
Rmod_allowed_funcs[["dnorm"]]    = structure(TRUE, cpp = "Rmod::dnorm")
Rmod_allowed_funcs[["pnorm"]]    = structure(TRUE, cpp = "Rmod::pnorm")
Rmod_allowed_funcs[["dlnorm"]]   = structure(TRUE, cpp = "Rmod::dlnorm")
Rmod_allowed_funcs[["plnorm"]]   = structure(TRUE, cpp = "Rmod::plnorm")
Rmod_allowed_funcs[["dunif"]]    = structure(TRUE, cpp = "Rmod::dunif")
Rmod_allowed_funcs[["punif"]]    = structure(TRUE, cpp = "Rmod::punif")
Rmod_allowed_funcs[["dexp"]]     = structure(TRUE, cpp = "Rmod::dexp")
Rmod_allowed_funcs[["pexp"]]     = structure(TRUE, cpp = "Rmod::pexp")
Rmod_allowed_funcs[["dgamma"]]   = structure(TRUE, cpp = "Rmod::dgamma")
Rmod_allowed_funcs[["pgamma"]]   = structure(TRUE, cpp = "Rmod::pgamma")
Rmod_allowed_funcs[["dbeta"]]    = structure(TRUE, cpp = "Rmod::dbeta")
Rmod_allowed_funcs[["pbeta"]]    = structure(TRUE, cpp = "Rmod::pbeta")
Rmod_allowed_funcs[["dgenbeta"]] = structure(TRUE, cpp = "Rmod::dgenbeta")
Rmod_allowed_funcs[["pgenbeta"]] = structure(TRUE, cpp = "Rmod::pgenbeta")
# nocov end

# functions that only occur in derivatives (not allowed in models) but require a C++ name (in addition to Rmod_allowed_funcs)
# (logb() is used as natural logarithm in derivative rules, see .onLoad(), but C++'s std::logb() is a different function)
Rmod_cpp_only_funcs = c("digamma" = "Rmod::digamma", "logb" = "std::log")

# string paste binary operator
"%+%" = function(a, b) paste0(a, b)

#' The Generalized Beta Distribution
#'
#' @description
#' Density and cumulative probability functions for the generalized Beta
#' distribution. Similar to [stats::pbeta()] and [stats::dbeta()] but with
#' arbitrary bounds instead of fixed `[0, 1]`.
#'
#' @param x,q Vector of quantiles.
#' @param shape1 First shape parameter.
#' @param shape2 Second shape parameter.
#' @param min Lower bound. (default = `0`)
#' @param max Upper bound. (default = `1`)
#'
#' @returns `dgenbeta` returns the density, `pgenbeta` returns the cumulative probability.
#'
#' @usage
#' dgenbeta(x, shape1, shape2, min = 0, max = 1)
#' pgenbeta(q, shape1, shape2, min = 0, max = 1)
#'
#' @name genbeta
#'
#' @export
dgenbeta = function(x, shape1, shape2, min = 0, max = 1) {
  z = (x - min) / (max - min)
  dens = dbeta(z, shape1, shape2) / (max - min)
  dens[x < min | x > max] = 0
  return(dens)
}

#' @rdname genbeta
#'
#' @usage
#' NULL
#'
#' @export
pgenbeta = function(q, shape1, shape2, min = 0, max = 1) {
  z = (q - min) / (max - min)
  pbeta(z, shape1, shape2)
}

# add derivative rules to the Deriv package
#' @importFrom stats pnorm
#' @importFrom stats dnorm

#' @importFrom stats plnorm
#' @importFrom stats dlnorm

#' @importFrom stats punif
#' @importFrom stats dunif

#' @importFrom stats pexp
#' @importFrom stats dexp

#' @importFrom stats pgamma
#' @importFrom stats dgamma

#' @importFrom stats pbeta
#' @importFrom stats dbeta

# nocov start
.onLoad = function(libname, pkgname) {

  e = Deriv::drule

  # derivative rules only w.r.t. the supported arguments (see Rmod_distr_sigs), i.e. the cut-off value/quantile and the key parameters
  # arguments without a (closed-form) derivative throw a "Rmod_noderiv" error when Deriv evaluates the rule (see Derivstr())
  # all calls are positional (C++ does not support named arguments)
  # logb() is used for the natural logarithm, as Deriv substitutes all formal argument names of a function in its rules,
  # i.e. log() would be replaced by the 'log' argument of the d-functions (log = FALSE)

  # Normal (dnorm, pnorm) already included in Deriv::drule

  # Log-Normal
  e[["plnorm"]] = alist(
    q       = dlnorm(q, meanlog, sdlog),
    meanlog = -q * dlnorm(q, meanlog, sdlog),
    sdlog   = -q * (logb(q) - meanlog) / sdlog * dlnorm(q, meanlog, sdlog)
  )

  e[["dlnorm"]] = alist(
    x       = -dlnorm(x, meanlog, sdlog) * (sdlog^2 + logb(x) - meanlog) / (x * sdlog^2),
    meanlog =  dlnorm(x, meanlog, sdlog) * (logb(x) - meanlog) / sdlog^2,
    sdlog   =  dlnorm(x, meanlog, sdlog) * ((logb(x) - meanlog)^2 - sdlog^2) / sdlog^3
  )

  # Uniform
  e[["punif"]] = alist(
    q   = dunif(q, min, max),
    min = (q - max) / (max - min) * dunif(q, min, max),
    max = (min - q) / (max - min) * dunif(q, min, max)
  )

  e[["dunif"]] = alist(
    x   = 0,
    min =  dunif(x, min, max) / (max - min),
    max = -dunif(x, min, max) / (max - min)
  )

  # Exponential
  e[["pexp"]] = alist(
    q    = dexp(q, rate),
    rate = q * dexp(q, rate) / rate
  )

  e[["dexp"]] = alist(
    x    = -rate * dexp(x, rate),
    rate =  dexp(x, rate) * (1 / rate - x)
  )

  # Gamma (rate parametrization only)
  e[["pgamma"]] = alist(
    q     = dgamma(q, shape, rate),
    shape = stop("Rmod_noderiv:pgamma:shape"),
    rate  = q * dgamma(q, shape, rate) / rate
  )

  e[["dgamma"]] = alist(
    x     = dgamma(x, shape, rate) * ((shape - 1) / x - rate),
    shape = dgamma(x, shape, rate) * (logb(x) + logb(rate) - digamma(shape)),
    rate  = dgamma(x, shape, rate) * (shape / rate - x)
  )

  # Beta
  e[["pbeta"]] = alist(
    q      = dbeta(q, shape1, shape2),
    shape1 = stop("Rmod_noderiv:pbeta:shape1"),
    shape2 = stop("Rmod_noderiv:pbeta:shape2")
  )

  e[["dbeta"]] = alist(
    x      = dbeta(x, shape1, shape2) * ((shape1 - 1) / x - (shape2 - 1) / (1 - x)),
    shape1 = dbeta(x, shape1, shape2) * (digamma(shape1 + shape2) - digamma(shape1) + logb(x)),
    shape2 = dbeta(x, shape1, shape2) * (digamma(shape1 + shape2) - digamma(shape2) + logb(1 - x))
  )

  # Generalized Beta
  e[["pgenbeta"]] = alist(
    q      = dgenbeta(q, shape1, shape2, min, max),
    shape1 = stop("Rmod_noderiv:pgenbeta:shape1"),
    shape2 = stop("Rmod_noderiv:pgenbeta:shape2"),
    min    = (q - max) / (max - min) * dgenbeta(q, shape1, shape2, min, max),
    max    = (min - q) / (max - min) * dgenbeta(q, shape1, shape2, min, max)
  )

  e[["dgenbeta"]] = alist(
    x      = dgenbeta(x, shape1, shape2, min, max) * ((shape1 - 1) / (x - min) - (shape2 - 1) / (max - x)),
    min    = dgenbeta(x, shape1, shape2, min, max) * ((shape1 + shape2 - 1) / (max - min) - (shape1 - 1) / (x - min)),
    max    = dgenbeta(x, shape1, shape2, min, max) * ((shape2 - 1) / (max - x) - (shape1 + shape2 - 1) / (max - min)),
    shape1 = dgenbeta(x, shape1, shape2, min, max) * (digamma(shape1 + shape2) - digamma(shape1) + logb((x - min) / (max - min))),
    shape2 = dgenbeta(x, shape1, shape2, min, max) * (digamma(shape1 + shape2) - digamma(shape2) + logb((max - x) / (max - min)))
  )

  # register the knitr engine for ```{rmod} chunks
  if (requireNamespace("knitr", quietly = TRUE)) {
    knitr::knit_engines$set(rmod = rmod_engine)
  }

}

# deactivate CRAN check notes about named arguments as unquoted symbols used in alist()
utils::globalVariables(c(
  "q", "x", "meanlog", "sdlog", "min", "max", "rate", "shape",
  "shape1", "shape2"
))
# nocov end
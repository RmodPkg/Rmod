# This file is used to describe the Rmod package as such and how to write an
#   Rmod file.

#' @name Rmod-package
#' @aliases Rmod
#' @title Solve dynamic models in discrete time
#' @description The typical use case is solving dynamic economic models specified in a
#' plain-text Rmod file that defines model primitives such as first-order
#' conditions and resource constraints. From this model file, Rmod generates
#' efficient code in pure R or hybrid R and C++ via Rcpp to solve dynamic
#' transition paths. Optionally, it can bundle this code into an R package for repeated use.
#' @details The following sections explain in more detail the grammar of Rmod files, the block keywords, Rmod objects, and simple examples.
#' @includeRmd inst/manual/Rmod_package.Rmd
#'
#' @seealso
#' Further topics about using Rmod:
#' * How to write Rmod blocks: \link{Rmod-blocks}
#' * How to use the Rmod pre-processor: \link{Rmod-preprocessor}
#' * How to compile a model: \link{compileRmod}
#'
#' @inherit compileRmod examples
#' @author Philip Schuster, \email{philschus.dev@gmail.com}
#'
## usethis namespace: start
#' @importFrom Deriv Deriv
#' @importFrom Deriv Simplify
#' @importFrom utils capture.output
#' @importFrom utils head
#' @importFrom utils packageVersion
#' @importFrom utils sessionInfo
## usethis namespace: end
#' @keywords internal
NULL

#' @name Rmod-blocks
#'
#' @title Write an Rmod file: blocks and keywords
#'
#' @description This man page describes the different Rmod blocks.
#'
#' @includeRmd inst/manual/blocks_details.Rmd
#'
#' @inherit Rmod-package seealso
#'
#' @keywords internal
NULL

#' @name Rmod-preprocessor
#'
#' @title Write an Rmod file: the pre-processor
#'
#' @description This man page describes the Rmod pre-processor.
#'
#' @includeRmd inst/manual/preproc_details.Rmd
#'
#' @inherit Rmod-package seealso
#'
#' @keywords internal
NULL

#' @title Unpack a list into individual variables
#'
#' @description Assign each element of a list to a variable of the same name in the specified environment.
#'
#' @param inputlist A list object with named elements.
#'
#' @param writeList Name of the list object itself that is also written to `envir`.
#'        Use `writeList = NULL` to skip writing.
#'
#' @param envir Environment where to assign the variables (default = `parent.frame()`).
#'
#' @export
unpacks = function(inputlist, writeList = "Rmoddata", envir = parent.frame()) {
  number_of_list_elements = length(inputlist)
  names_of_list_elements  = names(inputlist)

  for (counter in 1:number_of_list_elements) {
    assign(names_of_list_elements[counter], inputlist[[counter]], envir = envir)
  }
  if (!is.null(writeList)) assign(writeList, inputlist, envir = envir)
}

#' @title Pack individual variables into a list
#'
#' @description Assign individual variables to a list based on a character vector
#' containing the variable names.
#'
#' @param namelist A character vector containing the variable names.
#'
#' @param envir Environment where to look for the variables (default = `parent.frame()`).
#'
#' @export
packs = function(namelist, envir = parent.frame()) {
  number_of_list_elements = length(namelist)

  outlist = list()

  for (counter in 1:number_of_list_elements) {
    outlist[[namelist[counter]]] = get(namelist[counter], envir = envir)
  }
  return(outlist)
}

#' @title Initialize an array of arbitrary dimension with zeros
#'
#' @description Create a zero-filled array with the given dimensions.
#'
#' @details Note that even a one-dimensional variable (e.g. `zeros(n)`) is technically handled as a matrix with one row.
#'
#' @param ... Length of every dimension separated by commas.
#'
#' @examples
#'
#' A1d_row = zeros(10)
#'
#' A2d = zeros(10, 3)
#'
#' A3d = zeros(10, 3, 2)
#'
#' @export
zeros = function(...) {
  x = array(0.0, dim = c(...))
  if (length(dim(x)) == 1) {
    return(matrix(x, 1, dim(x)))
  }
  return(x)
}

#' @title Take the partial derivative of a function using `Deriv::Deriv()`
#'
#' @description Compute the partial derivative of a function with respect to one variable.
#'
#' @details This is a wrapper function for `Deriv::Deriv()` that globally controls the use of intermediate terms (`cache.exp`).
#'
#' @param f A valid `R` function with an implicit return.
#'
#' @param var The variable with respect to which the derivative of `f` is taken. `var` can either be the variable or a string of the variable name.
#'
#' @param envir The environment where `.use_interm_terms` is defined (default = `parent.frame()`, i.e. the caller environment).
#'
#' @returns An `R` function
#'
#' @examples
#'
#' f = function(x, y) x^2 + y^3
#' partial(f, x)
#'
#' g = function(x) if (a > 0) x^2 else x^3
#' partial(g, "x")
#'
#' @export
partial = function(f, var, envir = parent.frame()) {

  if (!exists(".use_interm_terms", envir = envir)) {
    .use_interm_terms = FALSE
  } else {
    .use_interm_terms = get(".use_interm_terms", envir = envir)
  }

  drule = if (exists(".Rmod_drule", envir = envir)) get(".Rmod_drule", envir = envir) else Deriv::drule

  return(Deriv::Deriv(f, as.character(substitute(var)), cache.exp = .use_interm_terms, drule = drule))
}

# prints detailed information on f(x) and x in compact and non-compact view
print_iter = function(iter, stepsize, error, Res, xx, neq, dyn = FALSE, full = FALSE, width = getOption("width")) {

  # print C-printf-style
  Rprintf = function(...) cat(sprintf(...), sep = "")

  width_per_var = 14L # e.g. ' -1.000000e+00'
  width_offset  = 28L + nchar(neq)
  width_offset_compact = 74L

  verbose_compact = max(1L, (width - width_offset_compact) %/% (2 * width_per_var))
  verbose_wrap    = max(1L, (width - width_offset) %/% width_per_var)

  nn = length(Res) %/% neq

  if (dyn) {
    fstr = "max(|f(x)|):"
    xstr = "mean(x):"
  } else {
    fstr = "       f(x):"
    xstr = "      x:"
  }

  if ((neq <= verbose_compact) || !full) { # compact view

    Rprintf("iter: %3i  ", iter)
    if (iter == 0) Rprintf("stepsize: -     ") else Rprintf("stepsize: 2^%-3d ", stepsize)
    Rprintf(" error: % e ", error)
    if (full) {
      Rprintf(paste0(" ", fstr, " "))
      for (i in 1:neq) {
        tmp = Res[i + seq(from = 0, by = neq, length.out = nn)]
        Rprintf("% e ", tmp[which.max(abs(tmp))])
      }
      Rprintf(paste0(" ", xstr, " "))
      for (i in 1:neq) {
        tmp = xx[i + seq(from = 0, by = neq, length.out = nn)]
        Rprintf("% e ", mean(tmp))
      }
    }
    Rprintf("\n")

  } else { # non-compact view

    Rprintf("\niter: %3i     ", iter)
    if (iter == 0) Rprintf("stepsize:  -") else Rprintf("stepsize:  2^%-3d ", stepsize)
    Rprintf("\n                 error: % e", error)

    if (full) {
      vars    = c("Res", "xx")
      varstr0 = c(paste0("\n           ", fstr, " "),
                  paste0("\n               ", xstr, " "))
      varstr  = "\n                        "

      for (j in seq_along(vars)) {
        for (i in 1:neq) {
          if (i %% verbose_wrap == 1 || verbose_wrap == 1) {
            if (i == 1) Rprintf(varstr0[j]) else Rprintf(varstr)
            Rprintf("%*s%i] ", nchar(neq) + 2 - nchar(i), "[", i)
          }
          tmp = get(vars[j])[i + seq(from = 0, by = neq, length.out = nn)]
          if (j == 1) { # Res
            if (any(is.nan(tmp))) {
              Rprintf("          %s ", NaN)
            } else {
              Rprintf("% e ", tmp[which.max(abs(tmp))])
            }
          } else { # xx
            Rprintf("% e ", mean(tmp))
          }
        }
      }
    }
    Rprintf("\n")
  }
}

# simple solver for system of non-linear equations with mandatory jacobian function
# a lightweight replacement for multiroot() {rootSolve} with occasionally binding constraints
# (similar to minmax-algorithm for non-linear complementarity problems from Miranda & Fackler, 2002)
# constraints has to be a data.frame of form:
# e.g. constraints = data.frame("var" = 2, "slack.eq" = 2, "min" = 0.0, "max" = 5.0, "slack.oth" = FALSE) // order of arguments matters, not the names
findroot = function(f, start, constraints = NULL, maxiter = 100L, maxstep = 9L, tol = 1e-8, logs = FALSE, verbose = "medium", envir = parent.frame(), ...) {

  fname = attr(f, "fname")
  if (is.null(fname)) fname = as.character(substitute(f))
  environment(f) = envir

  iter    = 0
  xx      = start
  nn      = length(xx)

  terminways = c("max.iter", "small.resid", "non.finite") # 3 ways of terminating the algorithm
  termin = terminways[1]

  neq     = length(start)
  nconstr = nrow(constraints)
  if (is.null(nconstr)) nconstr = 0

  if (nconstr > 0) {
    Jac_update_allowed = rep(TRUE, nconstr)
    pos_jac_diag = rep(FALSE, nconstr)
    sl.eq_other = constraints[, 5]
  }

  repeat {

    iter = iter + 1

    Res        = suppressWarnings(f(xx, ...)) # f() returns resid that has jac as attr
    Jac        = matrix(attr(Res, "jac"), ncol = nn)
    attributes(Res)  = NULL
    Res_temp   = Res

    if (nconstr > 0) {
      for (jj in 1:nconstr) {
        if (iter == 1) pos_jac_diag[jj] = Jac[constraints[jj, 2], constraints[jj, 1]] > 0
        dmin = constraints[jj, 3] - xx[constraints[jj, 1]]
        dmax = constraints[jj, 4] - xx[constraints[jj, 1]]
        Res_old = Res_temp[constraints[jj, 2]]
        Res[constraints[jj, 2]] = min(max(Res_old, dmin), dmax)

        if (((Res_old < dmin) || (Res_old > dmax)) && Jac_update_allowed[jj]) {
          Jac[constraints[jj, 2], ] = 0
          Jac[constraints[jj, 2], constraints[jj, 1]] = -1
        }
      }
    }

    error = max(abs(Res))

    # logs of iteration information
    if (logs) {
      if (!exists("Rmodlog", envir = envir)) {
        assign("Rmodlog", new.env(), envir = envir)
        Rmodlog_env = envir$Rmodlog
      } else {
        Rmodlog_env = get("Rmodlog", envir = envir)
      }
      assign(paste0("R_findroot_iter_", iter - 1),
             list("Jac" = Jac,
                  "Res" = Res,
                  "x" = xx,
                  "Jac_update_allowed" = if (nconstr > 0) Jac_update_allowed else NULL,
                  "error" = error),
             envir = Rmodlog_env)
    }

    if (verbose %in% c("full", "medium")) {
      if (iter == 1) {
        cat("Starting root finder for ", fname[length(fname)], "() [number of equations: ", length(xx), ", of which potentially slack: ", nconstr, "]:\n", sep = "")
        print_iter(0, 0, error, Res, xx, neq, dyn = FALSE, full = (verbose == "full"))
      }
    }

    if (!is.finite(error)) {
      termin = terminways[3] # "non.finite"
      break
    }

    if (error < tol) {
      termin = terminways[2] # "small.resid"
      break
    }

    if (iter > maxiter) {
      termin = terminways[1] # "max.iter"
      break
    }

    dxx = -solve(Jac, Res)
    error_old = Inf
    xx_old    = xx

    step  = 1 # reset step-size

    for (s in 1:maxstep) {
      xx   = xx_old + step * dxx

      Res   = suppressWarnings(f(xx, .compJac = FALSE, ...)) # additional call of f() required
      attributes(Res) = NULL
      Res_temp = Res

      if (nconstr > 0) {
        for (jj in 1:nconstr) {
          dmin = constraints[jj, 3] - xx[constraints[jj, 1]]
          dmax = constraints[jj, 4] - xx[constraints[jj, 1]]
          Res_old = Res_temp[constraints[jj, 2]]
          if (((Res_old < dmin) || (Res_old > dmax)) && sl.eq_other[jj]) {
            Jac_update_allowed[jj] = FALSE
          } else {
            Jac_update_allowed[jj] = TRUE
          }
          Res[constraints[jj, 2]] = min(max(Res_old, dmin), dmax)
        }
      }

      error2 = max(abs(Res))
      if (is.finite(error2) && (error2 < error)) break
      if (is.finite(error2) && (error2 > error_old)) {
        step = step * 2
        break
      }
      error_old = error2
      if (is.nan(error_old)) error_old = Inf
      step = step / 2

    }

    if (verbose %in% c("full", "medium")) print_iter(iter, -(s - 1), error2, Res, xx, neq, dyn = FALSE, full = (verbose == "full"))

  } # repeat

  out                = list()
  out$root           = xx
  out$f.root         = f(xx, .compJac = FALSE, ...)
  out$iter           = iter - 1
  out$estim.precis   = max(abs(out$f.root))
  out$terminated     = termin

  if (verbose %in% c("full", "medium")) cat("findroot terminated because of:", termin, "\n")

  if (nconstr > 0 && termin != "small.resid" && any(pos_jac_diag)) {
    warning("findroot: no convergence. The slack equation(s) ", paste(constraints[pos_jac_diag, 2], collapse = ", "),
            " increase(s) in the constrained variable at the starting values. ",
            "Check the sign convention of the slack equation(s).", call. = FALSE)
  }

  return(out)
}


#' @title Find the steady state of an Rmod model
#'
#' @description Solves the system of non-linear equations characterizing the steady state for a given
#' residual-Jacobian function and starting guesses.
#'
#' @details The `constraints` data frame should contain the constraints as rows.
#' The columns are (in this order):
#'
#' - `var`: string of the variable name,
#' - `slack.eq`: integer number of the corresponding slack equation,
#' - `min`: minimum value (double),
#' - `max`: maximum value (double).
#'
#' `-Inf` and `Inf` are valid boundary values.
#'
#' Errors, such as a near-singular Jacobian, non-finite values, or maximum iterations reached, are thrown and can be caught by the user.
#'
#' @param tt Time period for which the steady state is computed. `tt = 1` is the initial steady state. `tt = tend` is the final steady state.
#'
#' @param f The residual-Jacobian function of the steady state system (default = `Rmodfunc$ss_func` in `envir`).
#'
#' @param x0vars A vector of either numerical starting guesses or the names of the corresponding calibration variables (default = `Rmodctrl$guess$x0ss` in `envir`).
#'
#' @param constraints A data frame with optional occasionally binding constraints (default = `Rmodctrl$bounds$ss` if exists else `NULL`).
#'
#' @param maxiter Maximum number of Newton step iterations (default = `200L`).
#'
#' @param maxstep If a Newton step does not lead to an improvement the step is halved. `maxstep` is the maximum number of times a step is halved this way before proceeding to the next step (default = `9L`).
#'
#' @param tol Tolerance level which the error (measured as `max(abs())` of the output of the residual function) has to fall below to achieve convergence (default = `1e-8`).
#'
#' @param logs Logical indicating whether at each iteration full information should be stored in an `Rmodlog` environment, which is generated in the caller environment (default = `FALSE`).
#'
#' @param verbose Possible choices: `"full"`, `"medium"`, `"short"` or `"error_only"` (default = `"medium"`).
#'
#' @param envir Environment where `Rmodctrl`, `Rmodfunc` and model variables and user-functions are defined (default = `parent.frame()`, i.e. the caller environment).
#'
#' @export
ss = function(tt, f, x0vars, constraints, maxiter = 200L, maxstep = 9L, tol = 1e-8, logs = FALSE, verbose = "medium", envir = parent.frame()) {

  if (!(verbose %in% c("full", "medium", "short", "error_only"))) stop(paste0("Invalid argument 'verbose = ", verbose, "'."))

  if (missing(tt)) stop("'tt' argument missing.")
  if (missing(f)) f                     = get("Rmodfunc", envir = envir)$ss_func
  if (missing(x0vars)) x0vars           = get("Rmodctrl", envir = envir)$guess$x0ss
  if (missing(constraints)) constraints = get("Rmodctrl", envir = envir)$bounds$ss

  attr(f, "fname") = "ss_func"

  if (all(is.numeric(x0vars))) {
    x0 = x0vars
  } else {
    x0 = eval(parse(text = paste0("c(", paste0(x0vars, collapse = ", "), ")")), envir = envir)
  }

  useCpp = FALSE

  if (exists(".useCpp", envir = envir) && get(".useCpp", envir = envir)) useCpp = TRUE

  if (!useCpp) {
    .ssR(tt, f, x0, constraints, maxiter, maxstep, tol, logs, verbose, envir)
  } else {
    if (is.null(constraints)) constraints = data.frame()
    myRmoddata = packs(names(get("Rmoddata", envir = envir)), envir = envir)
    .ssC = get(".ssC", envir = envir)
    .ssC(tt, x0, constraints, maxiter, maxstep, tol, logs, verbose, width = getOption("width"), InData = myRmoddata)
    unpacks(myRmoddata, envir = envir)
  }
}

.ssR = function(tt, f, x0, constraints, maxiter = 200L, maxstep = 9L, tol = 1e-8, logs = FALSE, verbose = "medium", envir = parent.frame()) {

  error_thrown = FALSE

  tryCatch({xxout = findroot(f, x0, tol = tol, maxiter = maxiter, maxstep = maxstep, constraints = constraints, logs = logs, verbose = verbose, envir = envir, tt = tt)},
          error = function(e) {
            message(paste0(e))
            error_thrown <<- TRUE
          })
  if (error_thrown) stop("No proper convergence in ss()!")
  if (!(xxout$terminated == "small.resid")) stop("No proper convergence in ss()!")

  if (verbose %in% c("full", "medium", "short")) message("Steady state for tt = ", tt, " successfully computed!\n\n")
}

#' @title Find the calibration of an Rmod model
#'
#' @description Solves the system of non-linear equations characterizing the calibration for a given
#' residual-Jacobian function (or partitioned block functions `Rmodfunc$calib_func1`, ...) and starting guesses.
#'
#' @param f The residual-Jacobian function of the calibration system (default = `Rmodfunc$calib_func` in `envir`).
#'
#' @param x0 A vector of starting guesses (default = `Rmodctrl$guess$x0calib`).
#'
#' @param constraints A data frame with optional occasionally binding constraints (default = `Rmodctrl$bounds$calib` if exists else `NULL`).
#'
#' @param fill_after Logical indicating whether all time dependent variables and parameters should be set to the calibration values (default = `TRUE`).
#'
#' @param print_vals Prints calibration values of variables (default = `TRUE`).
#'
#' @param print_info Prints info about the model dynamics (default = `TRUE`).
#'
#' @param verbose Possible choices: `"full"`, `"medium"`, `"short"` or `"error_only"` (default = `"short"`).
#'
#' @inherit ss params details
#'
#' @returns A list of the endogenous variables including which are non-predetermined and which are forward-looking, as well as the eigenvalues of the system (invisibly).
#'
#' @export
calib = function(f,
                 x0,
                 constraints,
                 maxiter = 200L,
                 maxstep = 9L,
                 tol = 1e-8,
                 logs = FALSE,
                 fill_after = TRUE,
                 print_vals = TRUE,
                 print_info = TRUE,
                 verbose = "short",
                 envir = parent.frame())
{

  if (!(verbose %in% c("full", "medium", "short", "error_only"))) stop(paste0("Invalid argument 'verbose = ", verbose, "'."))

  Rmodctrl = get("Rmodctrl", envir = envir)
  Rmodfunc = get("Rmodfunc", envir = envir)

  if (missing(f))   f = Rmodfunc[grepl("^calib_func[0-9]+", names(Rmodfunc))]
  if (missing(x0)) x0 = Rmodctrl$guess$x0calib
  if (missing(constraints)) constraints = Rmodctrl$bounds$calib

  nblocks = length(f)
  if (nblocks != length(x0)) stop("Inconsistent number of calibration systems and starting guesses.")

  roots = NULL
  root_names = NULL

  for (i in seq_len(nblocks)) {

    error_thrown = FALSE

    if (verbose %in% c("full", "medium")) {
      cat("\nCalibration block ", i, ": ", paste(names(x0[[i]]), collapse = ", "), "\n", sep = "")
    }
    if (verbose == "short") {
      cat("\rSolving calibration blocks [", i, "/", nblocks, "]", sep = "")
    }

    f_tmp = f[[i]]
    attr(f_tmp, "fname") = paste0("calib_func", i)

    tryCatch({xxout = findroot(f_tmp, unname(x0[[i]]), constraints = constraints[[i]], maxiter = maxiter, maxstep = maxstep, tol = tol, logs = logs, verbose = verbose, envir = envir)},
             error = function(e) {
               if (verbose == "short") message(paste0(" No proper convergence for: ", paste(names(x0[[i]]), collapse = ", "), sep = ""))
               message(paste0(e))
               error_thrown <<- TRUE
             })
    if (error_thrown) stop("No proper convergence in calib()!")
    if (xxout$terminated != "small.resid") stop("No proper convergence in calib()!")

    roots = c(roots, xxout$root)
    root_names = c(root_names, names(x0[[i]]))

  }

  if (fill_after) fillafter(tt = 1, calib = TRUE, envir = envir)

  if (verbose %in% c("full", "medium", "short")) message("\nCalibration successfully found!\n\n")

  if (print_vals && !is.null(root_names)) {
    tmp_order = orderN(root_names)
    roots = roots[tmp_order]
    root_names = root_names[tmp_order]
    fprintvals(roots, root_names, 3)
  }

  out = list()

  if (print_info && fill_after) {
    if (exists("fprintinfo")) out$info = fprintinfo(Rmodctrl)
    if (exists("checkBK")) out$eigval = checkBK(Rmodctrl, TRUE, envir = envir)
  }

  return(invisible(out))
}

# fills all time-dependent parameters and variables with calib or ss values
fillafter = function(myvars, tt = 1, calib = TRUE, envir = parent.frame()) {

  Rmodctrl = get("Rmodctrl", envir = envir)

  if (missing(myvars)) myvars = Rmodctrl$fillaftervars

  tend     = Rmodctrl$tend

  for (ii in seq_along(myvars)) {
    temp_var = unlist(strsplit(myvars[ii], "[", fixed = TRUE))[1]
    temp_ind = paste0("[", unlist(strsplit(myvars[ii], "[", fixed = TRUE))[2])

    if (calib) {
      temp_repl = paste0(temp_var, "0", sub(",?\\s*tt\\]", "\\]", temp_ind, perl = TRUE))
      temp_repl = sub("[]", "", temp_repl, fixed = TRUE)
    } else {
      temp_repl = myvars[ii]
      temp_repl = sub("tt]", paste0(tt, "]"), temp_repl, fixed = TRUE)
    }

    eval(parse(text = paste0(sub("\\btt\\b", paste0(tt, ":", tend), myvars[ii], perl = TRUE), " = ", temp_repl)), envir = envir)
  }
}

# collects and prepares data for dynsolve
dyncollect = function(myRmodctrl, envir) {

  tend   = myRmodctrl$tend
  nendo  = myRmodctrl$dynsolve$nendo
  nlag   = myRmodctrl$dynsolve$nlag
  nlead  = myRmodctrl$dynsolve$nlead

  pvars   = myRmodctrl$dyncollect$pvars
  pvars0  = myRmodctrl$dyncollect$pvars0

  yy = matrix(NA, nendo, tend + nlag + nlead)

  rowoffset = 0

  for (ii in seq_along(pvars)) {

    tmp_pvar0 = get(pvars0[ii], envir = envir)
    pelems = length(tmp_pvar0)

    yy[1:pelems + rowoffset, ] = cbind(
      array(tmp_pvar0, dim = c(pelems, nlag)),
      array(get(pvars[ii], envir = envir), dim = c(pelems, tend)),
      array(get(pvars[ii], envir = envir)[(pelems*(tend-1)+1):(pelems*tend)], dim = c(pelems, nlead))
    )
    rowoffset = rowoffset + pelems
  }

  yyy = matrix(yy, ncol = 1)

  return(yyy)
}

# checks if dynsolve() converged as intended
dyncheck = function(myRmodctrl, tol = 1e-2, envir) {

  vars = myRmodctrl$dyncollect$vars

  # if no brackets
  temp = unlist(lapply(vars, function(x)
    if (substr(x, nchar(x), nchar(x)) == "]")
      paste0(substr(x, 1, nchar(x) - 1), ",tend]", "-", substr(x, 1, nchar(x) - 1), ",tend-1]")
    else paste0(x, "[tend]", "-", x, "[tend-1]")))
  temp  = paste0("c(", paste0(temp, collapse = ","), ")")
  error = eval(parse(text = temp), envir = envir)

  return(if (max(abs(error)) > tol) FALSE else TRUE)
}

#' @title Solve for the transition path of an Rmod model
#'
#' @description Computes the transition path of a model after specifying a shock.
#'
#' @details Errors, such as a near-singular Jacobian, non-finite values, or maximum iterations reached, are thrown and can be caught by the user.
#' A warning is thrown (unless `verbose = "error_only"`) if there is a significant deviation of
#' the endogenous variables between their last and second-to-last period ("no proper convergence to final steady state").
#' This can occur if `tend` was set too low.
#'
#' @param starttime Start period when the transition should start (default = `1L`). This is the period when a new information set is revealed to the agents.
#'
#' @param maxiter Maximum number of iterations (default = `20L`).
#'
#' @param maxstep Number of maximal backsteps (always halving) per iteration (default = `9L`).
#'
#' @param tol Tolerance level which the error (measured as `max(abs())` of the output of the residual function) has to fall below to achieve convergence (default = `1e-8`).
#'
#' @param finalss Compute final steady state first (default = `TRUE`). If `TRUE` the arguments `maxstep`, `logs` and `verbose` are passed on to the call of `ss()`.
#'
#' @param logs Logical indicating whether at each iteration full information should be stored in an `Rmodlog` environment, which is generated in the caller environment (default = `FALSE`).
#'
#' @param verbose Possible choices: `"full"`, `"medium"`, `"short"`, `"error_only"` (default = `"medium"`).
#'
#' @param envir Environment where `Rmodctrl`, `Rmodfunc` and model variables and user-functions are defined (default = `parent.frame()`, i.e. the caller environment).
#'
#' @returns Logical indicating whether there was a proper convergence to the final steady state.

#' @export
dynsolve = function(starttime = 1L,
                    maxiter = 20L,
                    maxstep = 9L,
                    tol = 1e-8,
                    finalss = TRUE,
                    logs = FALSE,
                    verbose = "medium",
                    envir = parent.frame())
{

  if (!(verbose %in% c("full", "medium", "short", "error_only"))) stop(paste0("Invalid argument 'verbose = ", verbose, "'."))

  Rmodfunc   = get("Rmodfunc", envir = envir)
  Rmodctrl   = get("Rmodctrl", envir = envir)

  useCpp = FALSE

  if (exists(".useCpp", envir = envir) && get(".useCpp", envir = envir)) useCpp = TRUE

  if (!useCpp) {
    check_success = .dynsolveR(starttime, maxiter, maxstep, tol, finalss, logs, verbose, Rmodctrl, Rmodfunc, envir)
  } else {
    myRmoddata = packs(names(get("Rmoddata", envir = envir)), envir = envir)
    .dynsolveC = get(".dynsolveC", envir = envir)
    check_success = .dynsolveC(starttime, maxiter, maxstep, tol, finalss, logs, verbose, width = getOption("width"), Rmodctrl, InData = myRmoddata)
    unpacks(myRmoddata, envir = envir)
  }

  if (!check_success && !(verbose == "error_only")) warning("dynsolve(): No proper convergence to the final steady state. Try to set a higher value for 'tend'.")

  return(invisible(check_success))
}

.dynsolveR = function(starttime, maxiter, maxstep, tol, finalss, logs, verbose, Rmodctrl, Rmodfunc, envir) {

  Rmodctrldynsolve = Rmodctrl$dynsolve

  check_success = FALSE

  tend        = Rmodctrl$tend

  if (finalss) {
    f           = Rmodfunc$ss_func
    x0vars      = Rmodctrl$guess$x0ss
    x0 = eval(parse(text = paste0("c(", paste0(x0vars, collapse = ", "), ")")), envir = envir)
    constraints = Rmodctrl$bounds$ss
    # Note: uses default maxiter and tol of ss() not those passed for dynsolve
    .ssR(tt = tend, f = f, x0 = x0, constraints = constraints, maxstep = maxstep, logs = logs, verbose = verbose, envir = envir)
  }

  nendo       = Rmodctrldynsolve$nendo
  # nvar        = Rmodctrldynsolve$nvar
  nlag        = Rmodctrldynsolve$nlag
  # nlead       = Rmodctrldynsolve$nlead
  npredet     = Rmodctrldynsolve$npredet
  ind         = Rmodctrldynsolve$ind       # position in yyy relative to last predet in t (=0) [1 is first control]
  nzpos       = Rmodctrldynsolve$nzpos
  nz          = Rmodctrldynsolve$nz
  constraints = Rmodctrldynsolve$bounds

  sparse = !(length(nz) == 0)

  ntot   = nendo * (tend - starttime + 1)
  ntot2  = ntot - nendo
  # ncont  = nendo - npredet

  # find total number of non-zero elements and cut-offs of Jac at beginning and end
  n_ind = length(ind)
  nztot = (tend - starttime) * nz
  ind_begin_list = list()
  ind_end_list   = list()
  ind_begin_offset = integer(0)
  ind_end_offset   = integer(0)

  for (tt in starttime:(tend - 1)) {
    ind_begin = which(ind + nendo * (tt - starttime) > 0)
    n_ind_begin = length(ind_begin)
    if (n_ind_begin == n_ind) break
    ind_begin_list[[length(ind_begin_list) + 1]]   = ind_begin
    if (sparse) {
      nz_begin = which(nzpos[, 2] %in% ind_begin)
      nz_begin_n = length(nz_begin)
      ind_begin_offset[length(ind_begin_offset) + 1] = nz_begin_n
      nztot = nztot - (nz - nz_begin_n)
    }
  }

  for (tt in (tend - 1):1) {
    ind_end = which(ind - nendo * (tend - 1 - tt) <= nendo)
    n_ind_end = length(ind_end)
    if (n_ind_end == n_ind) break
    ind_end_list[[length(ind_end_list) + 1]]   = ind_end
    if (sparse) {
      nz_end = which(nzpos[, 2] %in% ind_end)
      nz_end_n = length(nz_end)
      ind_end_offset[length(ind_end_offset) + 1] = nz_end_n
      nztot = nztot - (nz - nz_end_n)
    }
  }

  ind_begin_offset = c(0L, cumsum(ind_begin_offset))
  ind_end_offset   = c(0L, cumsum(rev(ind_end_offset)))

  yyy    = dyncollect(Rmodctrl, envir = envir) # independent of starttime

  # removes all before starttime, leads, lags, predets in first (starttime) period and controls in tend
  lagpredet_offset  = nlag * nendo + npredet
  starttime_offset = (starttime - 1) * nendo
  yyy_ind          = ((1 + starttime_offset):((tend - 1) * nendo)) + lagpredet_offset

  zzz = matrix(yyy[yyy_ind, ], ncol = 1)
  rownames(zzz) = rownames(yyy)[yyy_ind]

  # create Jacobian and Resids
  Res    = Matrix::Matrix(0.0, nrow = ntot2, ncol = 1, sparse = FALSE)

  if (sparse) {
    Jacsp_ind = matrix(0.0, nztot, 3)
  } else {
    Jac    = Matrix::Matrix(0.0, nrow = ntot2, ncol = ntot2, sparse = TRUE)
  }

  # bounds indices
  nconstr = nrow(constraints)
  if (is.null(nconstr)) nconstr = 0

  nconst_offset = as.vector(kronecker(1:(tend - starttime) - 1, nendo)) # + constraints[ii,1] or + constraints[ii,2]

  if (nconstr > 0) {
    Jac_update_allowed = rep(TRUE, nconstr * (tend - 1))
    slack_oth = rep(constraints[, 5], tend - 1)
    constr_offset = as.vector(kronecker(1:(tend - starttime) - 1, nconstr))
  }

  iter    = 0L

  if (verbose %in% c("full", "medium")) cat("Computing transition using Newton's method on stacked equation system:\n")

  # internal function that updates Res and Jacsp_ind or Jac (in parent.frame()) respectively
  dynf = function(f, .compJac = FALSE, envir = envir) {

    environment(f) = envir

    tt_begin = length(ind_begin_list)
    tt_end   = length(ind_end_list)

    tt_begin_offset = ind_begin_offset[tt_begin + 1]

    # Periods: beginning
    if (tt_begin > 0)
    for (tt in starttime:(starttime - 1 + tt_begin)) {
      tt_offset  = (tt - starttime) * nendo
      ins_ind    = ind + starttime_offset + tt_offset + lagpredet_offset
      ins        = yyy[ins_ind] # starttime_offset only needed when indexing yyy (not for zzz, Res or Jac)

      out        = f(ins, .compJac = .compJac, tt = tt)
      outRes     = out; attributes(outRes) = NULL

      iJacR      = (1:nendo) + tt_offset
      Res[iJacR] <<- outRes

      if (.compJac) {

        outJac     = attr(out, "jac")
        ind_begin  = ind_begin_list[[tt - starttime + 1]]

        if (sparse) {
          nz_begin = which(nzpos[, 2] %in% ind_begin)
          nz_begin_n = length(nz_begin)
          nz_offset = ind_begin_offset[tt - starttime + 1]
          Jacsp_ind[1:nz_begin_n + nz_offset, ] <<- cbind(nzpos[nz_begin, 1] + tt_offset, ind[nzpos[nz_begin, 2]] + tt_offset, outJac[nz_begin])
        } else {
          iJacC             = ind[ind_begin] + tt_offset
          Jac[iJacR, iJacC] <<- outJac[, ind_begin]
        }
      }
    }

    # Periods: middle
    for (tt in (starttime + tt_begin):(tend - 1 - tt_end)) {

      tt_offset  = (tt - starttime) * nendo
      ins_ind    = ind + starttime_offset + tt_offset + lagpredet_offset
      ins        = yyy[ins_ind] # starttime_offset only needed when indexing yyy (not for zzz, Res or Jac)

      out        = f(ins, .compJac = .compJac, tt = tt)
      outRes     = out; attributes(outRes) = NULL

      iJacR   = (1:nendo) + tt_offset
      Res[iJacR]         <<- outRes

      if (.compJac) {

        outJac     = attr(out, "jac")

        if (sparse) {
          nz_offset = (tt - starttime - tt_begin) * nz + tt_begin_offset
          Jacsp_ind[1:nz + nz_offset, ] <<- cbind(nzpos[, 1] + tt_offset, ind[nzpos[, 2]] + tt_offset, outJac)
        } else {
          iJacC              = ind + tt_offset
          Jac[iJacR, iJacC]  <<- outJac
        }
      }
    }

    # Period: end
    if (tt_end > 0)
    for (tt in (tend - tt_end):(tend - 1)) {

      tt_offset = (tt - starttime) * nendo
      ins_ind   = ind + starttime_offset + tt_offset + lagpredet_offset
      ins       = yyy[ins_ind] # starttime_offset only needed when indexing yyy (not for zzz, Res or Jac)

      out       = f(ins, .compJac = .compJac, tt = tt)
      outRes    = out; attributes(outRes) = NULL

      iJacR   = (1:nendo) + tt_offset
      Res[iJacR]         <<- outRes

      if (.compJac) {

        outJac     = attr(out, "jac")
        ind_end    = ind_end_list[[tend - tt]]

        if (sparse) {
          nz_end    = which(nzpos[, 2] %in% ind_end)
          nz_end_n  = length(nz_end)
          nz_offset = (tend - starttime - tt_begin - tt_end) * nz + tt_begin_offset + ind_end_offset[tt + tt_end - tend + 1]
          Jacsp_ind[1:nz_end_n + nz_offset, ] <<- cbind(nzpos[nz_end, 1] + tt_offset, ind[nzpos[nz_end, 2]] + tt_offset, outJac[nz_end])
        } else {
          iJacC              = ind[ind_end] + tt_offset
          Jac[iJacR, iJacC]  <<- outJac[, ind_end]
        }
      }
    }

  } # dynf

  start_time = Sys.time()

  repeat {

    iter = iter + 1

    # updates Res and Jacsp_ind or Jac
    dynf(Rmodfunc$dyn_func, .compJac = TRUE, envir = envir)

    Res_temp = Res

    if (nconstr > 0) {
      for (jj in 1:nconstr) {

        ind_var = constraints[jj, 1] + nconst_offset
        equ_offset = constraints[jj, 2] - constraints[jj, 1]
        ind_equ = ind_var + equ_offset

        dmin = constraints[jj, 3] - zzz[ind_var, 1]
        dmax = constraints[jj, 4] - zzz[ind_var, 1]

        Res_old = Res_temp[ind_equ, 1]
        Res[ind_equ] = pmin(pmax(Res_old, dmin), dmax)

        ind_bind = ((Res_old < dmin) | (Res_old > dmax)) & Jac_update_allowed[jj + constr_offset]
        ind_var_ind_bind = ind_var[ind_bind]

        if (sparse) {
          for (ii in ind_var_ind_bind) {
            temp_row_pos = which(Jacsp_ind[, 1] == (ii + equ_offset))
            Jacsp_ind[temp_row_pos, 3] = 0
            Jacsp_ind[min(temp_row_pos), 2] = ii # use first deleted entry
            Jacsp_ind[min(temp_row_pos), 3] = -1.0
          }
        } else {
          if (length(ind_var_ind_bind) > 0) {
            Jac[ind_var_ind_bind + equ_offset, ] = 0
            Jac[cbind(ind_var_ind_bind + equ_offset, ind_var_ind_bind)] = -1.0 # much faster than looping
          }
        }

      }
    }

    # create Jacobian
    if (sparse) Jac = Matrix::sparseMatrix(i = Jacsp_ind[, 1], j = Jacsp_ind[, 2], x = Jacsp_ind[, 3], dims = c(ntot2, ntot2))

    error  = max(abs(Res))

    # logs of iteration information
    if (logs == TRUE) {

      colnames(Jac) = rownames(zzz)
      rownames(Jac) = paste0(paste0("eq", 1:nendo), "[", as.vector(kronecker(starttime:(tend - 1), matrix(1, nendo, 1))), "]")
      rownames(Res) = rownames(Jac)

      if (!exists("Rmodlog", envir = envir)) {
        assign("Rmodlog", new.env(), envir = envir)
        Rmodlog_env = envir$Rmodlog
      } else {
        Rmodlog_env = get("Rmodlog", envir = envir)
      }
      assign(paste0("R_iter_", iter - 1),
             list("Jac" = Jacsp_ind,
                  "Res" = Res,
                  "x" = zzz,
                  "Jac_update_allowed" = if (nconstr > 0) Jac_update_allowed else NULL,
                  "error" = error),
             envir = Rmodlog_env)
    }

    if (verbose %in% c("full", "medium")) {
      if (iter == 1) {
        print_iter(0, 0, error, Res, zzz, nendo, dyn = TRUE, full = (verbose == "full"))
      }
    }

    if (!is.finite(error)) {
      stop("Transition: No convergence! Non-finite error!")
    }

    if (error < tol) {
      check_success = dyncheck(Rmodctrl, envir = envir)
      if (verbose %in% c("full", "medium", "short")) {
        message("Transition: Convergence!")
      }
      break
    }

    if (iter > maxiter) {
      stop("Transition: No convergence! Maximum iterations reached!")
    }

    # Newton update of guess
    dzzz = -Matrix::solve(Jac, Res)
    error_old = Inf
    zzz_old   = zzz

    step  = 1.0 # reset step-size

    for (s in 1:maxstep) {
      zzz = zzz_old + step * dzzz
      yyy[yyy_ind, ] = as.vector(zzz)

      dynf(Rmodfunc$dyn_func, .compJac = FALSE, envir = envir)

      Res_temp = Res

      if (nconstr > 0) {
        for (jj in 1:nconstr) {

          ind_var = constraints[jj, 1] + nconst_offset
          equ_offset = constraints[jj, 2] - constraints[jj, 1]
          ind_equ = ind_var + equ_offset

          dmin = constraints[jj, 3] - zzz[ind_var, 1]
          dmax = constraints[jj, 4] - zzz[ind_var, 1]

          Res_old = Res_temp[ind_equ]
          Res[ind_equ] = pmin(pmax(Res_old, dmin), dmax)

          ind_bind = ((Res_old < dmin) | (Res_old > dmax)) & slack_oth[jj + constr_offset]
          Jac_update_allowed[jj + constr_offset] = !ind_bind
        }
      }

      error2 = max(abs(Res))
      if (is.finite(error2) && (error2 < error)) break
      if (is.finite(error2) && (error2 > error_old)) {
        step = step * 2
        break
      }
      error_old = error2
      if (is.nan(error_old)) error_old = Inf
      step = step / 2

    }

    if (verbose %in% c("full", "medium")) {
      print_iter(iter, -(s - 1), error2, Res, zzz, nendo, dyn = TRUE, full = (verbose == "full"))
    }

  } # repeat

  stop_time = Sys.time()

  if (verbose %in% c("full", "medium")) cat("Elapsed time: ", format(round(as.numeric({tdiff = stop_time - start_time}), 4), nsmall = 4), " ", attr(tdiff, "units"), ".\n\n", sep = "")

  return(invisible(check_success))
}

#' @title Compute the Hodrick-Prescott trend
#'
#' @description Applies the Hodrick-Prescott (HP) filter to a given time series.
#'
#' @details The procedure returns the smoothed values \eqn{s} for the given series
#' \eqn{y} that solve the following problem
#'
#' \deqn{ \min_{\{s_t\}}\left\{(1/T)\sum_{t=1}^T(y_t-s_t)^2+(\lambda/T)\sum_{t=2}^{T-1}\left[(s_{t+1}-s_t)-(s_t-s_{t-1})\right]^2\right\} }
#'
#' where \eqn{\lambda} is the smoothing parameter and \eqn{T} is the number of observations.
#'
#' @param y A time series.
#'
#' @param lambda Smoothing parameter (default = `1600`).
#'
#' @returns A smoothed time series.
#'
#' @export
hpfilter = function(y, lambda = 1600) {

  n = length(y)

  if (n < 4) return(as.vector(y))

  xxx = 1:n

  iR = matrix(xxx, n, 5)
  iC = matrix(c(xxx - 2, xxx - 1, xxx, xxx + 1, xxx + 2), n, 5)
  iV = matrix(rep(c(1, -4, 6, -4, 1) * lambda + c(0, 0, 1, 0, 0), n), n, 5, byrow = n)

  # change 1st equation:
  iC[1, 1:2] = 1
  iV[1, 1:2] = 0
  iV[1, 3:5] = c(1, -2, 1) * lambda + c(1, 0, 0)

  # change 2nd equation:
  iC[2, 1]   = 1
  iV[2, 1]   = 0
  iV[2, 2:5] = c(-2, 5, -4, 1) * lambda + c(0, 1, 0, 0)

  # change 2nd to last equation:
  iC[n - 1, 5]   = n
  iV[n - 1, 5]   = 0
  iV[n - 1, 1:4] = c(1, -4, 5, -2) * lambda + c(0, 0, 1, 0)

  # change last equation:
  iC[n, 4:5] = n
  iV[n, 4:5] = 0
  iV[n, 1:3] = c(1, -2, 1) * lambda + c(0, 0, 1)

  D = Matrix::sparseMatrix(as.vector(iR), as.vector(iC), x = as.vector(iV))

  return(as.vector(Matrix::solve(D, y, sparse = TRUE)))
}

#' @title Remove the Hodrick-Prescott trend
#'
#' @inherit hpfilter params description details
#'
#' @returns A time-series with the smoothed trend removed.
#'
#' @export
hpfilter0 = function(y, lambda = 1600) y - hpfilter(y, lambda)

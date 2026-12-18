#' Define shocks for Rmod models
#'
#' @description In principle all shocks can be defined manually. However, Rmod
#' comes with some routines to support defining shocks. In particular, `extendpath`
#' and `stochsim` require shocks to be passed in form of a shock list.
#'
#' **Note**: Make sure that `tend` is sufficiently large compared to the period of the
#' last shock such that the phase-out horizon is long enough to allow for
#' convergence to the final steady state.
#'
#' @details The `shock_xxx` functions return a shock list. If a shock list is
#' passed in as an argument, `shock_xxx` will append the shock and return an
#' updated shock list. In contrast to `shock_xxx`, `var_stoch` will not evaluate
#' the shock but just store (potentially several) shock specifications in a list
#' to be passed to `stochsim`.
#'
#' An additive shock following an AR(1) process to model variable \eqn{X}
#' is defined as follows:
#'
#' \deqn{ X_t = \rho X_{t-1} + (1-\rho)\overline{X}_t + \epsilon_t}
#'
#' or equivalently
#'
#' \deqn{ X_t = \overline{X}_t + \lambda_t ~~\text{with}}
#'
#' \deqn{ \lambda_t = \rho \lambda_{t-1} + \epsilon_t}
#'
#' where \eqn{\overline{X}} is the before-shock state of \eqn{X} and
#' \eqn{\epsilon_t} is either a number (deterministic shock) or a random draw
#' from \eqn{\mathcal{N}(0, \sigma^2)}.
#'
#' For an impulse \eqn{\epsilon_t} is 0 for all but the first period of the
#' shock. If the argument `log_shock = TRUE` is used, the shock is added in log-terms:
#'
#' \deqn{ X_t = e^{\ln(\overline{X}_t) + \lambda_t}.}
#'
#' @name shocks
#'
#' @param shocklist A list of existing shocks the current shock should be
#' appended to (default = `list()`, i.e. an empty list). Used in `shock_xxx` functions.
#'
#' @param varlist An unevaluated list of variable shock specifications the current shock should be
#' appended to (default = `list()`, i.e. an empty list). Used in `var_stoch`.
#'
#' @param var A string naming the exogenous model variable.
#'
#' @param values A vector of numbers that should be added to `var` starting in
#' time `starttime`.
#'
#' @param rho The autoregressive coefficient in the AR(1) shock.
#'
#' @param sd The standard deviation \eqn{\sigma} of a random innovation in the AR(1) shock.
#'
#' @param shock A deterministic shock value instead of a random draw. This can
#' also be used to feed in your manually drawn innovations.
#'
#' @param log_shock Interpret the AR(1) process as additive in logs. (default = `FALSE`)
#'
#' @param starttime Period when the shock starts. (default = `1`) This is not necessarily the period when the
#' exogenous variable changes but when information about a change is revealed to the agents.
#'
#' @param periods Number of periods with consecutive random shocks for `stochsim`.
#'
#' @param duration Duration of an impulse. As an impulse in an AR(1) process
#' fades out only asymptotically, the shock is cut off after `duration` (default = `200`).
#'
#' @param tend End of the horizon for `shock_unknown` (default = `tend` if it exists, otherwise `300`).
#'
#' @examples
#' # An additive deterministic shock of 0.1 starting in tt = 10 lasting for
#' #   20 periods to variable X
#' shocklist = shock_add(var = "X", values = rep(0.1, 20), starttime = 10)
#'
#' # An unforeseeable additive shock to variable X (agents have naive 'same as today' expectations)
#' #   starting at 0.1 in tt = 1 and linearly increasing to 0.2 for 20 periods and staying there
#' shocklist = shock_unknown(var = "X",
#'                           values = seq(from = 0.1, to = 0.2, length.out = 20))
#'
#' # A stochastic impulse (random-draw from a normal distribution with mean 0
#' #   and standard deviation sd) in an AR(1) process
#' shocklist = shock_imp(var = "Y", rho = 0.95, sd = 0.1)
#'
#' # A deterministic impulse in an AR(1) process
#' shocklist = shock_imp(var = "Y", rho = 0.95, shock = 0.7)
#'
#' # A series of stochastic impulses in an AR(1) process with an additional
#' #   (random) impulse every period for the next 150 periods
#' shocklist = shock_stoch(var = "Z", rho = 0.95, sd = 0.1, periods = 150)
#'
#' # An unevaluated AR(1) shock specification for variables X and Y using logs to be
#' #   passed to stochsim()
#' varlist = var_stoch(var = "X", rho = 0.95, sd = 0.1, log_shock = TRUE)
#' varlist = var_stoch(varlist, var = "Y", rho = 0.97, sd = 0.2, log_shock = TRUE)
NULL

# unanticipated deterministic shocks
#' @rdname shocks
#' @export
shock_add = function(shocklist, var, values, log_shock = FALSE, starttime = 1) {

  if (missing(shocklist)) shocklist = list()

  tt_starttime = paste0("tt_", starttime)

  if (is.null(shocklist[[tt_starttime]])) shocklist[[tt_starttime]] = list()

  shocklist[[tt_starttime]] = append(shocklist[[tt_starttime]], list(list(var = var, values = values, log_shock = log_shock)))

  # reorder elements
  shocklist = shocklist[order(as.numeric(sub("tt_", "", names(shocklist))))]

  return(shocklist)
}

# unanticipated unknown deterministic shock (agents always expect no change in the shock in the future)
#' @rdname shocks
#' @export
shock_unknown = function(shocklist,
                         var,
                         values,
                         log_shock = FALSE,
                         starttime = 1,
                         tend = if (exists("tend", envir = parent.frame())) get("tend", parent.frame())  else 300) {

  if (missing(shocklist)) shocklist = list()

  for (i in seq_along(values)) {
    value = if (i > 1) values[i] - values[i - 1] else values[i]
    shocklist = shock_add(shocklist, var, rep(value, tend - starttime + 2 - i), log_shock = log_shock, starttime = starttime + i - 1)
  }
  return(shocklist)
}

# impulse either: sd or shock directly! (only AR(1))
#' @rdname shocks
#' @export
shock_imp = function(shocklist, var, rho, sd, shock, log_shock = FALSE, starttime = 1, duration = 200) {

  if (missing(shocklist)) shocklist = list()
  if (missing(shock)) shock = stats::rnorm(1, 0.0, sd)

  values = rho^((1:duration) - 1) * shock

  tt_starttime = paste0("tt_", starttime)

  if (is.null(shocklist[[tt_starttime]])) shocklist[[tt_starttime]] = list()

  shocklist[[tt_starttime]] = append(shocklist[[tt_starttime]], list(list(var = var, values = values, log_shock = log_shock)))

  # reorder elements
  shocklist = shocklist[order(as.numeric(sub("tt_", "", names(shocklist))))]

  return(shocklist)
}

# one additional impulse each period
#' @rdname shocks
#' @export
shock_stoch = function(shocklist, var, rho, sd, shock, log_shock = FALSE, starttime = 1, periods = 100) {

  if (missing(shocklist)) shocklist = list()

  if (missing(shock)) shock = stats::rnorm(periods, 0.0, sd)

  if (length(shock) != periods) stop("Length of exogenous shocks vector has to be equal to 'periods'.")

  for (s in 1:periods) {
    shocklist = shock_imp(shocklist, var = var, rho = rho, shock = shock[s], log_shock = log_shock, starttime = s + starttime - 1)
  }

  # reorder elements
  shocklist = shocklist[order(as.numeric(sub("tt_", "", names(shocklist))))]

  return(shocklist)
}

# similar to shock_stoch but evaluated later! cannot be mixed with other shocks, only one shock specification per variable, always starts in tt = 1
# used as input in stochsim()
#' @rdname shocks
#' @export
var_stoch = function(varlist, var, rho, sd, log_shock = FALSE, periods = 100) {

  if (periods < 1) stop("'periods' has to be a positive number!")

  if (missing(varlist)) varlist = data.frame()

  # delete row if exists
  rnames = row.names(varlist)
  rpos   = which(var == rnames)
  if (length(rpos) > 0) varlist = varlist[-rpos, ]

  varlist = rbind(varlist, structure(data.frame("rho" = rho, "sd" = sd, "log_shock" = log_shock, "periods" = periods), row.names = var))

  return(varlist)
}

#' @title Solve for the extended path of an Rmod model
#'
#' @description Computes the extended path of a model (Fair and Taylor, 1983).
#' The extended path involves solving a series of transition paths (`dynsolve`)
#' where new information is revealed to the model agents only one period at a time.
#'
#' @details The extended path is a way to use the perfect foresight solution algorithm
#' to solve a stochastic model. The solution is an approximation to the true rational
#' expectation solution as model agents do not form expectations about future random
#' shocks. They expect the expected value of a shock with probability 1 and are surprised
#' every period. In case of risk-averse agents this implies a violation of Jensen's
#' inequality. On the other hand, this method avoids other approximation techniques
#' such as linearization around a steady state or discretization of the state space.
#'
#' `extendpath` calls `dynsolve` multiple times under the hood.
#' Errors, such as a near-singular Jacobian, non-finite values, or maximum iterations reached,
#' are thrown and can be caught by the user.
#' A warning is thrown (unless `verbose = "error_only"`) if there is a significant deviation of
#' the endogenous variables between their last and second-to-last period ("no proper convergence to final steady state").
#' This can occur if `tend` was set too low.
#'
#' `extendpath` can also be used to simulate unanticipated deterministic shocks.
#'
#' @param shocklist A shock list as created by one of the `shock_xxx` functions.
#'
#' @param verbose Possible choices: `"full"`, `"medium"`, `"short"`, `"error_only"` (default = `"medium"`).
#'
#' @inherit dynsolve params
#'
#' @returns A list with element `num_check_fails`, the number of simulations that did not properly converge to the final steady state (invisibly).
#'
#' @examples
#' \dontrun{
#'
#' # compile and calibrate model
#' compileRmod("mymodel.Rmod", run = FALSE)
#' calib()
#'
#' # define shock for variable "TFP"
#' myshock = shock_stoch(var = "TFP", rho = 0.9, sd = 0.07, periods = 50)
#'
#' # compute extended path
#' extendpath(myshock)
#'
#' }
#'
#' @export
extendpath = function(shocklist,
                      maxiter = 20L,
                      maxstep = 9L,
                      tol = 1e-8,
                      verbose = "medium",
                      envir = parent.frame()
                      ) {

  if (!(verbose %in% c("full", "medium", "short", "error_only"))) stop(paste0("Invalid argument 'verbose = ", verbose, "'."))

  Rmodfunc   = get("Rmodfunc", envir = envir)
  Rmodctrl   = get("Rmodctrl", envir = envir)

  useCpp = FALSE

  if (exists(".useCpp", envir = envir) && get(".useCpp", envir = envir)) useCpp = TRUE

  if (!useCpp) {
    out = .extendpathR(shocklist, maxiter, maxstep, tol, verbose, Rmodfunc, Rmodctrl, envir)
  } else {
    myRmoddata = packs(names(get("Rmoddata", envir = envir)), envir = envir)
    .extendpathC = get(".extendpathC", envir = envir)

    out = .extendpathC(shocklist, maxiter, maxstep, tol, verbose, width = getOption("width"), Rmodctrl, InData = myRmoddata)
    unpacks(myRmoddata, envir = envir)
  }

  num_check_fails = out$num_check_fails
  if ((verbose != "error_only") && (num_check_fails > 0)) warning(paste0("extendpath(): ", num_check_fails,
    " simulation", if (num_check_fails > 1) "s", " did not properly converge to the final steady state. Try to set a higher value for 'tend'."))

  return(invisible(out))
}

.extendpathR = function(shocklist, maxiter, maxstep, tol, verbose, Rmodfunc, Rmodctrl, envir) {

  # print C-printf-style
  Rprintf = function(...) cat(sprintf(...), sep = "")

  num_check_fails = 0L

  exovars_names  = Rmodctrl$dyncollect$exovars

  shock_names  = names(shocklist)
  shock_tt     = as.numeric(substr(shock_names, 4, nchar(shock_names))) # extract xxx from "tt_xxx"
  shock_length = length(shocklist)
  last_dig     = nchar(shock_length)
  shock_offset = 0 # only for reporting
  extendpath_starttime = 1 # hard-coded for the moment (could be an argument)

  if (verbose %in% c("full", "medium")) cat("Solving extended path:\n")
  if (verbose == "full") {
    dynverbose = "full"
  } else {
    dynverbose = "error_only"
  }

  start_time = Sys.time()

  for (s in seq_along(shocklist)) {

    starttime = shock_tt[s]

    if ((s == extendpath_starttime) && (starttime != extendpath_starttime)) { # no shock in first period defined but run anyways to simulate shocks outside of shocklist
      if (verbose == "full") Rprintf("time = %i\n", 1)
      shock_offset = 1
      last_dig     = nchar(shock_length + shock_offset)
      check_success = .dynsolveR(starttime = extendpath_starttime,
                                 maxiter = maxiter,
                                 maxstep = maxstep,
                                 tol = tol,
                                 finalss = TRUE,
                                 logs = FALSE,
                                 verbose = dynverbose,
                                 Rmodfunc = Rmodfunc,
                                 Rmodctrl = Rmodctrl,
                                 envir = envir)
      num_check_fails = num_check_fails + !check_success

      if (verbose == "medium") Rprintf(paste0("\rForward solutions computed: [%", last_dig, "i/%", last_dig, "i]"), extendpath_starttime, shock_length + shock_offset)
    }

    current_time = shocklist[[s]]

    for (i in seq_along(current_time)) {
      current_shock = current_time[[i]]

      if (!(current_shock$var %in% exovars_names)) stop(current_shock$var, " is not a valid exogenous variable.")

      tmp_var = get(current_shock$var, envir = envir)

      # next check not relevant yet as exovars_names are unrolled variables
      if ((length(dim(tmp_var)) > 2) || (dim(tmp_var)[1] != 1)) stop(current_shock$var, " is a multi-dimensional variable, which is currently not supported for shocks.")

      nn = length(current_shock$values)
      mm = ncol(tmp_var)
      ll = min(nn, mm - starttime + 1)

      if (!current_shock$log_shock) {
        tmp_var[1:ll + starttime - 1] = tmp_var[1:ll + starttime - 1] + current_shock$values[1:min(nn, ll)]
      } else {
        tmp_var[1:ll + starttime - 1] = exp(log(tmp_var[1:ll + starttime - 1]) + current_shock$values[1:min(nn, ll)])
      }
      assign(current_shock$var, tmp_var, envir = envir)
    }

    if (verbose == "full") Rprintf("time = %i\n", starttime)
    check_success = .dynsolveR(starttime = starttime,
                               maxiter = maxiter,
                               maxstep = maxstep,
                               tol = tol,
                               finalss = TRUE,
                               logs = FALSE,
                               verbose = dynverbose,
                               Rmodfunc = Rmodfunc,
                               Rmodctrl = Rmodctrl,
                               envir = envir)
    num_check_fails = num_check_fails + !check_success
    if (verbose == "medium") Rprintf(paste0("\rForward solutions computed: [%", last_dig, "i/%", last_dig, "i]"), s + shock_offset, shock_length + shock_offset)
  }

  if (verbose %in% c("full", "medium")) message("\nExtended path computed!")

  stop_time = Sys.time()

  if (verbose %in% c("full", "medium"))
    cat("Elapsed time: ", format(round(as.numeric({tdiff = stop_time - start_time}), 4), nsmall = 4), " ", attr(tdiff, "units"), ".\n\n", sep = "")

  return(invisible(list("num_check_fails" = num_check_fails)))
}

#' @title Run a stochastic simulation of an Rmod model
#'
#' @description Computes moments and correlations of an Rmod model for a given
#' AR(1) process for one or several exogenous variables.
#'
#' @details Under the hood `stochsim` calls `extendpath` `runs` times with the same
#' shock specification, just with different random draws. The runs can be computed
#' in parallel. Shock specifications are created with `var_stoch`. There can only
#' be one specification per exogenous variable and start time is always period 1.
#'
#' Errors, such as a near-singular Jacobian, non-finite values, or maximum iterations reached,
#' are automatically caught.
#' These runs are then excluded from the averaged results and a warning is thrown (unless `verbose = "error_only"`).
#' A warning is thrown (unless `verbose = "error_only"`) if there is a significant deviation of
#' the endogenous variables between their last and second-to-last period ("no proper convergence to final steady state").
#' This can occur if `tend` was set too low.
#'
#' @param varlist A list of variable shock specifications as created by `var_stoch`.
#'
#' @param runs Number of repeated simulations. Output is reported as average over all runs.
#'
#' @param use_logs Variables are logged before computing statistics and detrending (default = `FALSE`).
#'
#' @param use_hpfilter Detrend variables using an HP-filter before computing statistics (default = `FALSE`).
#'
#' @param hpfilter_lambda Smoothing parameter of HP-filter (default = `1600`).
#'
#' @param nworkers Number of workers to be used for simulating different runs in parallel
#' (default = one less than detected number of cores on the current machine but at most 20).
#' Each worker is a separate R process that holds its own copy of the model data, so memory use grows roughly linearly with nworkers.
#' If the memory available to the session (for example in a container with a RAM limit) is exceeded,
#' the operating system may terminate the R session without any error message, and unsaved work is lost.
#' Choose `nworkers` conservatively, and note that `parallel::detectCores()` does not reflect memory limits.
#'
#' @inherit extendpath params
#'
#' @returns A list of standard deviations, autocorrelations and cross-correlations for all endogenous and exogenous variables (averaged over all runs).
#'
#' @examples
#' \dontrun{
#'
#' # compile and calibrate model
#' compileRmod("mymodel.Rmod", run = FALSE)
#' calib()
#'
#' # create list of variable shocks
#' myvar = var_stoch(var = "TFP", rho = 0.9, sd = 0.07, periods = 50)
#'
#' # run a stochastic simulation with 100 runs
#' results = stochsim(myvar, runs = 100)
#'
#' }
#'
#' @export
stochsim = function(varlist,
                    runs,
                    use_logs = FALSE,
                    use_hpfilter = FALSE,
                    hpfilter_lambda = 1600,
                    nworkers = min(max(1, min(20, parallel::detectCores() - 1)), runs),
                    maxiter = 20L,
                    maxstep = 9L,
                    tol = 1e-8,
                    verbose = "medium",
                    envir = parent.frame())
{

  if (!(verbose %in% c("full", "medium", "short", "error_only"))) stop(paste0("Invalid argument 'verbose = ", verbose, "'."))
  if (runs < 1)     stop("'runs' has to be a positive number!")
  if (nworkers < 1) stop("'nworkers' has to be a positive number!")

  Rmodfunc   = get("Rmodfunc", envir = envir)
  Rmodctrl   = get("Rmodctrl", envir = envir)

  useCpp = FALSE

  if (exists(".useCpp", envir = envir) && get(".useCpp", envir = envir)) useCpp = TRUE

  if (!useCpp) {
    out = .stochsimR(varlist, runs, use_logs, use_hpfilter, hpfilter_lambda, nworkers, maxiter, maxstep, tol, verbose, Rmodfunc, Rmodctrl, envir)
  } else {
    myRmoddata = packs(names(get("Rmoddata", envir = envir)), envir = envir)
    .stochsimC = get(".stochsimC", envir = envir)
    out = .stochsimC(varlist, runs, use_logs, use_hpfilter, hpfilter_lambda, nworkers, maxiter, maxstep, tol, verbose, Rmodctrl, InData = myRmoddata)
    unpacks(myRmoddata, envir = envir)
  }

  num_sims_excluded = out$num_sims_excluded
  if ((verbose != "error_only") && (num_sims_excluded > 0)) warning(paste0("stochsim(): ", num_sims_excluded,
    " extended path", if (num_sims_excluded > 1) "s were" else " was", " excluded because of numerical errors."), call. = FALSE)
  out$num_sims_excluded  = NULL

  num_check_fails = out$num_check_fails
  if ((verbose != "error_only") && (num_check_fails > 0)) warning(paste0("stochsim(): ", num_check_fails,
    " simulation", if (num_check_fails > 1) "s", " did not properly converge to the final steady state. Try to set a higher value for 'tend'."), call. = FALSE)
  out$num_check_fails = NULL

  return(out)
}

.stochsimR = function(varlist, runs, use_logs, use_hpfilter, hpfilter_lambda, nworkers, maxiter, maxstep, tol, verbose, Rmodfunc, Rmodctrl, envir) {

  # currently verbose = "full" the same as verbose = "medium". How could verbose == "full" look like?

  if (verbose %in% c("full", "medium")) cat("Stochastic simulation of", runs, (if (runs > 1) "runs" else "run"), "using", nworkers, (if (nworkers > 1) "workers:\n\n" else "worker:\n\n"))

  endovars_names = Rmodctrl$dyncollect$vars
  exovars_names  = Rmodctrl$dyncollect$exovars
  shock_names    = row.names(varlist)

  invalid_names  = !(shock_names %in% exovars_names)
  if (any(invalid_names)) stop(paste0(shock_names[invalid_names], collapse = ", "), ": not a valid exogenous variable.")

  shocks  = lapply(1:runs,
                   function(i) structure(lapply(seq_len(nrow(varlist)),
                                           function(x) list("rho" = varlist[x, "rho"],
                                                            "periods" = varlist[x, "periods"],
                                                            "log_shock" = varlist[x, "log_shock"],
                                                            "shock" = stats::rnorm(n = varlist[x, "periods"],
                                                            sd = varlist[x, "sd"]))
                                                ), names = shock_names))

  periods = max(varlist[, "periods"])

  myData  = packs(c(unlist(Rmodctrl$dyncollect[c("pvars", "pvars0", "exopvars", "exopvars0", "params")]), "tend"), envir = envir)
  myFuncs = sapply(Rmodctrl$funcnames, func2str, envir = envir)

  if (nworkers == 1) {
    if (requireNamespace("pbapply", quietly = TRUE)) {
      if (verbose %in% c("full", "medium")) pbapply::pboptions(style = 6, char = "[#-]") else pbapply::pboptions(type = "none")
      out = pbapply::pblapply(shocks, singlerun, periods = periods, use_logs = use_logs, use_hpfilter = use_hpfilter, hpfilter_lambda = hpfilter_lambda, maxiter = maxiter, maxstep = maxstep, tol = tol, Rmodfunc = Rmodfunc, Rmodctrl = Rmodctrl, myData = myData, myFuncs = myFuncs)
    } else {
      out = lapply(shocks, singlerun, periods = periods, use_logs = use_logs, use_hpfilter = use_hpfilter, hpfilter_lambda = hpfilter_lambda, maxiter = maxiter, maxstep = maxstep, tol = tol, Rmodfunc = Rmodfunc, Rmodctrl = Rmodctrl, myData = myData, myFuncs = myFuncs)
    }
  } else {
    if (requireNamespace("pbapply", quietly = TRUE)) {
      if (verbose %in% c("full", "medium")) pbapply::pboptions(style = 6, char = "[#-]") else pbapply::pboptions(type = "none")
      cl = parallel::makeCluster(nworkers)
      on.exit(parallel::stopCluster(cl), add = TRUE)
      out = pbapply::pblapply(shocks, singlerun, cl = cl, periods = periods, use_logs = use_logs, use_hpfilter = use_hpfilter, hpfilter_lambda = hpfilter_lambda, maxiter = maxiter, maxstep = maxstep, tol = tol, Rmodfunc = Rmodfunc, Rmodctrl = Rmodctrl, myData = myData, myFuncs = myFuncs)
    } else {
      cl = parallel::makeCluster(nworkers)
      on.exit(parallel::stopCluster(cl), add = TRUE)
      out = parallel::parLapply(cl, shocks, singlerun, periods = periods, use_logs = use_logs, use_hpfilter = use_hpfilter, hpfilter_lambda = hpfilter_lambda, maxiter = maxiter, maxstep = maxstep, tol = tol, Rmodfunc = Rmodfunc, Rmodctrl = Rmodctrl, myData = myData, myFuncs = myFuncs)
    }
  }

  out_mats = lapply(out, `[[`, "res")
  ok_mats  = !vapply(out_mats, function(x) any(!is.finite(x)), logical(1))

  num_sims_used     = sum(ok_mats)
  num_sims_excluded = sum(!ok_mats)

  if (num_sims_used > 0) {
    out_res = Reduce(`+`, out_mats[ok_mats]) / num_sims_used
  } else {
    out_res = matrix(NA_real_, nrow(out_mats[[1]]), ncol(out_mats[[1]]))
  }

  num_check_fails = Reduce(`+`, lapply(out, `[[`, "num_check_fails"))

  out_sd      = out_res[1, ]; names(out_sd) = c(endovars_names, exovars_names)
  out_autocor = out_res[2, ]; names(out_autocor) = c(endovars_names, exovars_names)
  out_cor     = out_res[3:nrow(out_res), ]; dimnames(out_cor) = list(c(endovars_names, exovars_names), c(endovars_names, exovars_names))

  if (verbose %in% c("full", "medium")) message("\nStochastic simulation finished!\n")

  return(list("sd" = out_sd, "autocor" = out_autocor, "cor" = out_cor, "num_sims_excluded" = num_sims_excluded, "num_check_fails" = num_check_fails))
}

singlerun = function(shocks,
                     periods,
                     use_logs,
                     use_hpfilter,
                     hpfilter_lambda,
                     maxiter,
                     maxstep,
                     tol,
                     Rmodfunc,
                     Rmodctrl,
                     myData,
                     myFuncs
                   ) {

    envir = new.env()

    unpacks(myData, envir = envir)
    eval(parse(text = myFuncs), envir = envir)

    shocklist = list()

    for (i in seq_along(shocks)) {
      shocklist = shock_stoch(shocklist,
                              var = names(shocks)[i],
                              rho = shocks[[i]]$rho,
                              shock = shocks[[i]]$shock,
                              log_shock = shocks[[i]]$log_shock,
                              periods = shocks[[i]]$periods)
    }

    num_check_fails = 0
    extendpath_success = FALSE

    tryCatch({
      out_check = .extendpathR(shocklist, maxiter = maxiter, maxstep = maxstep, tol = tol, verbose = "error_only", Rmodfunc = Rmodfunc, Rmodctrl = Rmodctrl, envir = envir)
      num_check_fails = out_check$num_check_fails
      extendpath_success = TRUE},
      error = function(e) NULL
    )

    endopvars_names = Rmodctrl$dyncollect$pvars
    exopvars_names  = Rmodctrl$dyncollect$exopvars
    outpvars_names  = c(endopvars_names, exopvars_names)

    endovars_names = Rmodctrl$dyncollect$vars
    exovars_names  = Rmodctrl$dyncollect$exovars
    outvars_names  = c(endovars_names, exovars_names)

    # reshape multi-dim variables before rbind
    if (extendpath_success) {
      outvars = t(do.call(rbind,
                          mget(outpvars_names, envir = envir) |>
                            lapply(function(x) {
                              tmp_dim = dim(x)
                              attr(x, "dim") = c(prod(tmp_dim[-length(tmp_dim)]),
                                                      tmp_dim[length(tmp_dim)])
                              x})
                          )[, 1:periods]
                  )

      colnames(outvars) = outvars_names

      if (use_logs) {
        outvars = log(outvars)
      }

      if (use_hpfilter) {
        outvars = apply(outvars, 2, hpfilter0)
      }

      # as stacked matrix (easier to take means())
      out = rbind(apply(outvars, 2, stats::sd),      # 1st row
                  apply(outvars, 2, autocor),        # 2nd row
                  stats::cor(outvars))               # remaining rows
    } else {
      outvars_length = length(outvars_names)
      out = matrix(NA_real_, outvars_length + 2, outvars_length)
    }

    return(list(res = out, num_check_fails = num_check_fails))
  }

  autocor = function(x) {
    x0 = x[1:(length(x) - 1)];  x1 = x[2:length(x)]
    return(sum((x0 - mean(x)) * (x1 - mean(x))) / (length(x) - 1) / stats::var(x))
  }
#include "RcppEigenInclude.h"
// [[Rcpp::depends(RcppEigen)]]

#include "data.h"
#include "support.h"

T_resjac ss_func(const Eigen::ArrayXd& _ins, const bool _compJac, const int& _t0, T_Rmoddata& Rmoddata);

#include "static.h"

// findroot function for ss (and potentially calib) with variable number of input arguments
// template actually only necessary if one day I want to use different function, i.e. calib (no tt argument)
template <typename... Args>
T_findroot findroot(T_resjac (*f)(const Eigen::ArrayXd&, const bool, Args&... args),
                    const Eigen::ArrayXd& start,
                    const T_constraints& constraints,
                    const int maxiter,
                    const int maxstep,
                    const double tol,
                    const bool logs,
                    const std::string_view verbose,
                    const int width,
                    Args&... args) {
  Enum_Termin termin = max_iter;

  int iter = 0;
  Eigen::VectorXd xx = start.matrix();
  const int neq = start.size();
  const int nconstr = constraints.nrows();

  Eigen::ArrayXb Jac_update_allowed = Eigen::ArrayXb::Constant(nconstr, true);

  const Eigen::ArrayXi& constr_var      = constraints.var;
  const Eigen::ArrayXi& constr_slack_eq = constraints.slack_eq;
  const Eigen::ArrayXd& constr_min      = constraints.min;
  const Eigen::ArrayXd& constr_max      = constraints.max;
  const Eigen::ArrayXb& sl_eq_other     = constraints.sl_eq_other;

  T_resjac tmp_resjac;
  Eigen::ArrayXd Res, Res_temp;
  Eigen::ArrayXXd Jac;
  Eigen::VectorXd dxx, xx_old;

  int s2 = 0;
  double error = RMOD_ERR_MAX, error_old = RMOD_ERR_MAX, error2 = RMOD_ERR_MAX, step = 1.0;

  while (true) {
    iter++;

    tmp_resjac = f(xx, true, args...);  // compJac = true
    Res = tmp_resjac.resid;
    Jac = tmp_resjac.jac;
    Res_temp = Res;

    if (nconstr > 0) {
      for (int jj = 0; jj < nconstr; ++jj) {
        double dmin = constr_min[jj] - xx[constr_var[jj]];
        double dmax = constr_max[jj] - xx[constr_var[jj]];
        double Res_old = Res_temp[constr_slack_eq[jj]];
        Res[constr_slack_eq[jj]] = std::min(std::max(Res_old, dmin), dmax);

        if (((Res_old < dmin) || (Res_old > dmax)) && Jac_update_allowed[jj]) {
          Jac.row(constr_slack_eq[jj]) = Eigen::ArrayXd::Zero(neq);
          Jac(constr_slack_eq[jj], constr_var[jj]) = -1.0;
        }
      }
    }

    error = Res.hasNaN() ? std::numeric_limits<double>::quiet_NaN() : Res.abs().maxCoeff();

    if (logs) {
      // logs must be 'false' if doing parallel computations!
      Rcpp::Environment globenv = Rcpp::Environment::global_env();
      if (!globenv.exists("Rmodlog")) globenv["Rmodlog"] = Rcpp::new_env();
      Rcpp::Environment Rmodlog = globenv["Rmodlog"];
      Rcpp::List RmodlogList = Rcpp::List::create(Rcpp::Named("Jac")                = Rcpp::wrap(Jac),
                                                  Rcpp::Named("Res")                = Rcpp::wrap(Res),
                                                  Rcpp::Named("x")                  = Rcpp::wrap(xx),
                                                  Rcpp::Named("Jac_update_allowed") = Jac_update_allowed,  // what if nconstr == 0??
                                                  Rcpp::Named("error")              = Rcpp::wrap(error));
      Rmodlog["Cpp_findroot_iter_" + std::to_string(iter)] = RmodlogList;
    }

    if ((verbose == "full") || (verbose == "medium")) {
      if (iter == 1) {
        Rmod::print_iter(0, 0, error, Res, xx, neq, false, verbose == "full", width);
      }
    }

    if (!std::isfinite(error)) {
      termin = non_finite;  // "non.finite"
      break;
    }

    if (error < tol) {
      termin = small_resid;  // "small.resid"
      break;
    }

    if (iter > maxiter) {
      termin = max_iter;  // "max.iter"
      break;
    }

    auto lu = Jac.matrix().fullPivLu();

    if (lu.rcond() < 2e-15) {
      termin = singular_jac;
      break;
    }
    dxx = -(lu.solve(Res.matrix()));


    error_old = RMOD_ERR_MAX;
    xx_old = xx;

    step = 1.0;  // reset step-size

    for (int s = 1; s <= maxstep; s++) {
      xx = xx_old + step * dxx;

      tmp_resjac = f(xx, false, args...);  // compJac = false
      Res = tmp_resjac.resid;
      Res_temp = Res;

      if (nconstr > 0) {
        for (int jj = 0; jj < nconstr; ++jj) {
          double dmin = constr_min[jj] - xx[constr_var[jj]];
          double dmax = constr_max[jj] - xx[constr_var[jj]];
          double Res_old = Res_temp[constr_slack_eq[jj]];
          Res[constr_slack_eq[jj]] = std::min(std::max(Res_old, dmin), dmax);

          if (((Res_old < dmin) || (Res_old > dmax)) && sl_eq_other[jj]) {
            Jac_update_allowed[jj] = false;
          } else {
            Jac_update_allowed[jj] = true;
          }
        }
      }

      s2 = s;
      error2 = Res.hasNaN() ? std::numeric_limits<double>::quiet_NaN() : Res.abs().maxCoeff();
      if (std::isfinite(error2) && (error2 < error)) break;
      if (std::isfinite(error2) && (error2 > error_old)) {
        step *= 2;
        break;
      }
      error_old = error2;
      if (!std::isfinite(error_old)) error_old = RMOD_ERR_MAX;
      step /= 2;
    }

    if ((verbose == "full") || (verbose == "medium")) Rmod::print_iter(iter, -(s2 - 1), error2, Res, xx, neq, false, verbose == "full", width);
  }

  if ((verbose == "full") || (verbose == "medium")) {
    Rcpp::Rcout << "findroot terminated because of: ";

    switch (termin) {
      case max_iter:
        Rcpp::Rcout << "max.iter\n";
        break;
      case non_finite:
        Rcpp::Rcout << "non.finite\n";
        break;
      case singular_jac:
        Rcpp::Rcout << "singular.jac\n";
        break;
      default:
        Rcpp::Rcout << "small.resid\n";
    }
  }

  tmp_resjac = f(xx, false, args...);  // compJac = false
  Res = tmp_resjac.resid;
  error = Res.hasNaN() ? std::numeric_limits<double>::quiet_NaN() : Res.abs().maxCoeff();

  return T_findroot(xx, Res, iter - 1, error, termin);
}

// internal ss() function that passes data within C++
void ss_cpp(const int tt, const Eigen::ArrayXd& ins, const T_constraints& constraints, const int maxiter, const int maxstep, const double tol, const bool logs,
            const std::string_view verbose, const int width, T_Rmoddata& Rmoddata) {
  const int n       = ins.size();
  const int nconstr = constraints.nrows();

  if ((verbose == "full") || (verbose == "medium")) Rcpp::Rcout << "Starting root finder (C++) for ss_func() [number of equations: " << n << ", of which potentially slack: " << nconstr << "]:\n";

  bool term_small_resid = false;

  try {
    T_findroot out = findroot(&ss_func, ins, constraints, maxiter, maxstep, tol, logs, verbose, width, tt, Rmoddata);
    if (out.terminated == small_resid) term_small_resid = true;
  }
  catch (const std::exception& e) {
    throw std::runtime_error("No proper convergence in ss()!");
  }

  if (!term_small_resid) throw std::runtime_error("No proper convergence in ss()!");

  if ((verbose == "full") || (verbose == "medium") || (verbose == "short")) cpp_message("Steady state for tt = " + std::to_string(tt) + " successfully computed!\n\n");
}

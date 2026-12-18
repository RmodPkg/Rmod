#include "RcppEigenInclude.h"
// [[Rcpp::depends(RcppEigen)]]

#include "data.h"
#include "support.h"
#include "static.h"
#include "dynamic.h"
#include "interface_dynamic.h"

// wrapper for dynsolve_cpp as Rcpp entry point
bool dynsolveC(const int starttime, const int maxiter, const int maxstep, const double tol, const bool finalss, const bool logs,
               const std::string& verbose, const int width, const Rcpp::List& Rmodctrl, Rcpp::List& InData) {

  T_Rmoddata Rmoddata = T_Rmoddata(InData);

  const bool check_success = dynsolve_cpp(starttime, maxiter, maxstep, tol, finalss, logs, verbose, width, T_Rmodctrl(Rmodctrl), Rmoddata);

  Rmoddata.toRcppList(InData);
  return check_success;
}

Rcpp::List extendpathC(const Rcpp::List& shocklist, const int maxiter, const int maxstep, const double tol, const std::string& verbose, const int width, const Rcpp::List& Rmodctrl, Rcpp::List& InData) {

  T_Rmoddata Rmoddata = T_Rmoddata(InData);

  const int num_check_fails = extendpath_cpp(T_shocklist(shocklist), maxiter, maxstep, tol, verbose, width, T_Rmodctrl(Rmodctrl), Rmoddata);

  Rmoddata.toRcppList(InData);
  return Rcpp::List::create(Rcpp::Named("num_check_fails") = num_check_fails); // hardcoded for now
}

Rcpp::List stochsimC(const Rcpp::DataFrame& varlist, const int runs, const bool use_logs, const bool use_hpfilter, const double hpfilter_lambda,
                     const int nworkers, const int maxiter, const int maxstep, const double tol, const std::string& verbose, const Rcpp::List& Rmodctrl, Rcpp::List& InData) {

  T_Rmoddata Rmoddata = T_Rmoddata(InData);

  T_stochsim out = stochsim_cpp(T_varlist(varlist), runs, use_logs, use_hpfilter, hpfilter_lambda, nworkers, maxiter, maxstep, tol, verbose, T_Rmodctrl(Rmodctrl), Rmoddata);

  Rmoddata.toRcppList(InData);

  Rcpp::NumericVector out_sd = Rcpp::wrap(out.sd);
  out_sd.names() = Rcpp::wrap(out.names);
  Rcpp::NumericVector out_autocor = Rcpp::wrap(out.autocor);
  out_autocor.names() = Rcpp::wrap(out.names);
  Rcpp::NumericMatrix out_cor = Rcpp::wrap(out.cor);
  Rcpp::colnames(out_cor) = Rcpp::wrap(out.names);
  Rcpp::rownames(out_cor) = Rcpp::wrap(out.names);

  return Rcpp::List::create(Rcpp::Named("sd") = out_sd, Rcpp::Named("autocor") = out_autocor, Rcpp::Named("cor") = out_cor, Rcpp::Named("num_sims_excluded") = out.num_sims_excluded, Rcpp::Named("num_check_fails") = out.num_check_fails); // partly hard-coded for now
}

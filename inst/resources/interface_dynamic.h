#ifndef RMOD_INTERFACE_DYNAMIC_H
#define RMOD_INTERFACE_DYNAMIC_H

// [[Rcpp::export(".dynsolveC")]]
bool dynsolveC(const int starttime, const int maxiter, const int maxstep, const double tol, const bool finalss, const bool logs,
               const std::string& verbose, const int width, const Rcpp::List& Rmodctrl, Rcpp::List& InData);

// [[Rcpp::export(".extendpathC")]]
Rcpp::List extendpathC(const Rcpp::List& shocklist, const int maxiter, const int maxstep, const double tol, const std::string& verbose, const int width, const Rcpp::List& Rmodctrl, Rcpp::List& InData);

// [[Rcpp::export(".stochsimC")]]
Rcpp::List stochsimC(const Rcpp::DataFrame& varlist, const int runs, const bool use_logs, const bool use_hpfilter, const double hpfilter_lambda,
                     const int nworkers, const int maxiter, const int maxstep, const double tol, const std::string& verbose, const Rcpp::List& Rmodctrl, Rcpp::List& InData);

#endif  // RMOD_INTERFACE_DYNAMIC_H

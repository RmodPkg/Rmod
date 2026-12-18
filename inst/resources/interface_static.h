#ifndef RMOD_INTERFACE_STATIC_H
#define RMOD_INTERFACE_STATIC_H

// [[Rcpp::export(".ssC")]]
void ssC(const int tt, const Eigen::ArrayXd& x0, const Rcpp::DataFrame& constraints, const int maxiter, const int maxstep, const double tol, const bool logs, const std::string& verbose, const int width, Rcpp::List& InData);

#endif  // RMOD_INTERFACE_STATIC_H

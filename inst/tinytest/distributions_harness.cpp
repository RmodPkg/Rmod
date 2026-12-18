// Test harness for inst/resources/distributions.h (used in test_distributions.R)

#include <RcppEigen.h>
// [[Rcpp::depends(RcppEigen, BH)]]
// [[Rcpp::plugins(cpp17)]]
// [[Rcpp::plugins(openmp)]]

#include <unsupported/Eigen/AutoDiff>

#define RMOD_DISTR_BOOST
#include "distributions.h"

#include <string>
#include <vector>

using ADS = Eigen::AutoDiffScalar<Eigen::VectorXd>;

template <typename T>
T distr_call(const std::string& f, const std::vector<T>& v) {
  if (f == "dnorm") return Rmod::dnorm(v[0], v[1], v[2]);
  if (f == "pnorm") return Rmod::pnorm(v[0], v[1], v[2]);
  if (f == "dlnorm") return Rmod::dlnorm(v[0], v[1], v[2]);
  if (f == "plnorm") return Rmod::plnorm(v[0], v[1], v[2]);
  if (f == "dunif") return Rmod::dunif(v[0], v[1], v[2]);
  if (f == "punif") return Rmod::punif(v[0], v[1], v[2]);
  if (f == "dexp") return Rmod::dexp(v[0], v[1]);
  if (f == "pexp") return Rmod::pexp(v[0], v[1]);
  if (f == "dgamma") return Rmod::dgamma(v[0], v[1], v[2]);
  if (f == "pgamma") return Rmod::pgamma(v[0], v[1], v[2]);
  if (f == "dbeta") return Rmod::dbeta(v[0], v[1], v[2]);
  if (f == "pbeta") return Rmod::pbeta(v[0], v[1], v[2]);
  if (f == "dgenbeta") return Rmod::dgenbeta(v[0], v[1], v[2], v[3], v[4]);
  if (f == "pgenbeta") return Rmod::pgenbeta(v[0], v[1], v[2], v[3], v[4]);
  if (f == "gamma") return Rmod::gamma(v[0]);
  Rcpp::stop("unknown function");
}

// double versions evaluated over the rows of a matrix of arguments
// [[Rcpp::export]]
Rcpp::NumericVector distr_eval(const std::string& f, const Rcpp::NumericMatrix& a) {
  Rcpp::NumericVector out(a.nrow());
  for (int i = 0; i < a.nrow(); ++i) {
    std::vector<double> v(a.ncol());
    for (int j = 0; j < a.ncol(); ++j) v[j] = a(i, j);
    out[i] = (f == "digamma") ? Rmod::digamma(v[0]) : distr_call<double>(f, v);
  }
  return out;
}

// AutoDiff: value and gradient w.r.t. all arguments
// [[Rcpp::export]]
Rcpp::NumericVector distr_grad(const std::string& f, const Rcpp::NumericVector& a) {
  const int n = a.size();
  std::vector<ADS> v(n);
  for (int i = 0; i < n; ++i) v[i] = ADS(a[i], Eigen::VectorXd::Unit(n, i));
  const ADS r = distr_call<ADS>(f, v);
  Rcpp::NumericVector out(n + 1);
  out[0] = r.value();
  for (int i = 0; i < r.derivatives().size(); ++i) out[i + 1] = r.derivatives()(i);
  return out;
}

// AutoDiff with mixed arguments: AD expression, double and AD without derivatives
// [[Rcpp::export]]
Rcpp::NumericVector distr_mixed(double x, double mean, double sd) {
  const ADS xa(x, Eigen::VectorXd::Unit(2, 0));
  const ADS ya(1.0, Eigen::VectorXd::Unit(2, 1));
  const ADS sd0(sd);
  const ADS r = Rmod::pnorm(2.0 * xa * ya, mean, sd0);
  return Rcpp::NumericVector::create(r.value(), r.derivatives()(0), r.derivatives()(1));
}

// parallel evaluation (thread-safety, no exceptions): sum of finite results, number of finite results, number of NaN results
// [[Rcpp::export]]
Rcpp::NumericVector distr_parallel(int n) {
  std::vector<double> out(n), out_nan(n);
#ifdef _OPENMP
#pragma omp parallel for num_threads(4)
#endif
  for (int i = 0; i < n; ++i) {
    const double x = 0.001 + 5.0 * i / n;
    out[i] = Rmod::pgamma(x, 2.5, 1.3) + Rmod::pbeta(x / 5.1, 2.5, 0.7) + Rmod::dgamma(x, 0.5, 2.0) + Rmod::digamma(x) + Rmod::dbeta(x / 5.1, 0.3, 0.3);
    out_nan[i] = Rmod::pnorm(x, -1.0, -1.0) + Rmod::gamma(-std::round(x)) + Rmod::digamma(-std::round(x)) + Rmod::pgamma(x, -1.0, 1.0);
  }
  double sum = 0.0, n_finite = 0.0, n_nan = 0.0;
  for (int i = 0; i < n; ++i) {
    if (std::isfinite(out[i])) {
      sum += out[i];
      n_finite += 1.0;
    }
    if (std::isnan(out_nan[i])) n_nan += 1.0;
  }
  return Rcpp::NumericVector::create(sum, n_finite, n_nan);
}

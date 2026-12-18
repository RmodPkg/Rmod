// Test harness for inst/resources/integrate.h (used in test_integrate.R)

#include <RcppEigen.h>
// [[Rcpp::depends(RcppEigen, BH)]]
// [[Rcpp::plugins(cpp17)]]
// [[Rcpp::plugins(openmp)]]

#include <unsupported/Eigen/AutoDiff>

#include "distributions.h"
#include "integrate.h"

#include <cmath>
#include <limits>
#include <vector>

using ADS = Eigen::AutoDiffScalar<Eigen::VectorXd>;

// plain double evaluation on rows of (a, b) for x * dlnorm(x, 0, 0.5)
// [[Rcpp::export]]
Rcpp::NumericVector int_eval_bounds(const Rcpp::NumericMatrix& bounds) {
  Rcpp::NumericVector out(bounds.nrow());
  auto f = [](const double x) { return x * Rmod::dlnorm(x, 0.0, 0.5); };
  for (int i = 0; i < bounds.nrow(); ++i) {
    out[i] = Rmod::integrate(f, bounds(i, 0), bounds(i, 1));
  }
  return out;
}

// AutoDiff: value and gradient w.r.t. (lb, ub, w1, w2) for (x - w1)^2 * exp(-w2 * x)
// [[Rcpp::export]]
Rcpp::NumericVector int_ad_grad(double lb, double ub, double w1, double w2) {
  const ADS a(lb, Eigen::VectorXd::Unit(4, 0));
  const ADS b(ub, Eigen::VectorXd::Unit(4, 1));
  const ADS v1(w1, Eigen::VectorXd::Unit(4, 2));
  const ADS v2(w2, Eigen::VectorXd::Unit(4, 3));
  auto f = [](const double x, const auto& p1, const auto& p2) {
    using std::exp;
    const auto d = x - p1;
    return d * d * exp(-p2 * x);
  };
  const ADS r = Rmod::integrate_ad(f, a, b, v1, v2);
  Rcpp::NumericVector out(5);
  out[0] = r.value();
  for (int i = 0; i < 4; ++i) out[i + 1] = r.derivatives()(i);
  return out;
}

// AutoDiff with infinite upper bound (double), AD lower bound, AD extra param, and zero-grad AD at Inf
// [[Rcpp::export]]
Rcpp::NumericVector int_ad_inf(double lb, double sig) {
  const ADS a(lb, Eigen::VectorXd::Unit(2, 0));
  const ADS s(sig, Eigen::VectorXd::Unit(2, 1));
  const ADS ub_zero(std::numeric_limits<double>::infinity(), Eigen::VectorXd::Zero(2));
  auto f = [](const double x, const auto& sd) {
    using Ret = std::conditional_t<Rmod::quad::is_ad<std::decay_t<decltype(sd)>>::value, ADS, double>;
    return Ret(x * Rmod::dlnorm(x, 0.0, sd));
  };
  const ADS r = Rmod::integrate_ad(f, a, ub_zero, s);
  return Rcpp::NumericVector::create(r.value(), r.derivatives()(0), r.derivatives()(1));
}

// AutoDiff with NaN bound (must return NaN value and NaN derivatives without throwing)
// [[Rcpp::export]]
Rcpp::NumericVector int_ad_nan(double lb) {
  const ADS a(lb, Eigen::VectorXd::Unit(2, 0));
  const ADS b(std::numeric_limits<double>::quiet_NaN(), Eigen::VectorXd::Unit(2, 1));
  auto f = [](const double x) { return std::exp(-x * x); };
  const ADS r = Rmod::integrate_ad(f, a, b);
  return Rcpp::NumericVector::create(r.value(), r.derivatives()(0), r.derivatives()(1));
}

// parallel evaluation (thread-safety, no exceptions): sum of finite results, number of finite results, number of NaN results
// [[Rcpp::export]]
Rcpp::NumericVector int_parallel(int n) {
  std::vector<double> out(n), out_nan(n);
  const double inf = std::numeric_limits<double>::infinity();
  const double nan = std::numeric_limits<double>::quiet_NaN();
#ifdef _OPENMP
#pragma omp parallel for num_threads(4)
#endif
  for (int i = 0; i < n; ++i) {
    const double a = 0.05 + 2.0 * i / n;
    auto f = [](const double x) { return x * Rmod::dlnorm(x, 0.0, 0.5); };
    out[i] = Rmod::integrate(f, a, inf);
    out_nan[i] = Rmod::integrate(f, nan, inf) + Rmod::integrate(f, inf, inf);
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

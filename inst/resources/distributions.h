// Distribution functions (pdfs and cdfs) and related special functions for Rmod models
//
// - C++ counterparts of the R functions supported in Rmod models (see Rmod_distr_sigs in R/distributions.R),
//   only with the supported arguments (cut-off value/quantile and key parameters) in the same (positional) order
// - must not call into R and must be thread-safe: they are evaluated in parallel loops (OpenMP)
// - must not throw: exceptions must not escape OpenMP regions (Boost.Math is used with a non-throwing error policy)
// - follow R's semantics (nmath) for boundaries of the support and invalid parameters (NaN)
// - Boost.Math (via the BH package) is only included if RMOD_DISTR_BOOST is defined (gamma and beta distributions, gamma, digamma)
// - if Eigen's AutoDiff module is included before this header, overloads for AutoDiffScalar arguments are defined
//   (derivatives consistent with the derivative rules for Deriv defined in R/aaa.R)

#ifndef RMOD_DISTRIBUTIONS_H
#define RMOD_DISTRIBUTIONS_H

#include <cmath>
#include <limits>
#include <type_traits>

#ifdef RMOD_DISTR_BOOST
#include <boost/math/special_functions/beta.hpp>
#include <boost/math/special_functions/digamma.hpp>
#include <boost/math/special_functions/gamma.hpp>
#endif

// R's Rmath.h (included via Rcpp) defines dnorm and pnorm as macros
#undef dnorm
#undef pnorm

namespace Rmod {

namespace distr {

constexpr double k_nan = std::numeric_limits<double>::quiet_NaN();
constexpr double k_inf = std::numeric_limits<double>::infinity();
constexpr double k_1_sqrt_2pi = 0.398942280401432677939946059934;  // 1/sqrt(2*pi)
constexpr double k_sqrt1_2 = 0.707106781186547524400844362105;     // 1/sqrt(2)

#ifdef RMOD_DISTR_BOOST
// never throw, return NaN/Inf instead (like R)
using policy = boost::math::policies::policy<
    boost::math::policies::domain_error<boost::math::policies::ignore_error>,
    boost::math::policies::pole_error<boost::math::policies::ignore_error>,
    boost::math::policies::overflow_error<boost::math::policies::ignore_error>,
    boost::math::policies::underflow_error<boost::math::policies::ignore_error>,
    boost::math::policies::evaluation_error<boost::math::policies::ignore_error>,
    boost::math::policies::rounding_error<boost::math::policies::ignore_error>,
    boost::math::policies::promote_double<false>>;
#endif

}  // namespace distr

// ---------------------------------------------------------------------------------------------------------------------
// Normal

inline double dnorm(const double x, const double mean = 0.0, const double sd = 1.0) {
  if (std::isnan(x) || std::isnan(mean) || std::isnan(sd)) return x + mean + sd;
  if (sd < 0.0) return distr::k_nan;
  if (!std::isfinite(sd)) return 0.0;
  if (!std::isfinite(x) && mean == x) return distr::k_nan;
  if (sd == 0.0) return (x == mean) ? distr::k_inf : 0.0;
  const double z = (x - mean) / sd;
  if (!std::isfinite(z)) return 0.0;
  return distr::k_1_sqrt_2pi * std::exp(-0.5 * z * z) / sd;
}

inline double pnorm(const double q, const double mean = 0.0, const double sd = 1.0) {
  if (std::isnan(q) || std::isnan(mean) || std::isnan(sd)) return q + mean + sd;
  if (!std::isfinite(q) && mean == q) return distr::k_nan;
  if (sd <= 0.0) {
    if (sd < 0.0) return distr::k_nan;
    return (q < mean) ? 0.0 : 1.0;
  }
  const double z = (q - mean) / sd;
  if (!std::isfinite(z)) return (q < mean) ? 0.0 : 1.0;
  return 0.5 * std::erfc(-z * distr::k_sqrt1_2);
}

// ---------------------------------------------------------------------------------------------------------------------
// Log-Normal

inline double dlnorm(const double x, const double meanlog = 0.0, const double sdlog = 1.0) {
  if (std::isnan(x) || std::isnan(meanlog) || std::isnan(sdlog)) return x + meanlog + sdlog;
  if (sdlog < 0.0) return distr::k_nan;
  if (!std::isfinite(x) && std::log(x) == meanlog) return distr::k_nan;
  if (sdlog == 0.0) return (std::log(x) == meanlog) ? distr::k_inf : 0.0;
  if (x <= 0.0) return 0.0;
  const double y = (std::log(x) - meanlog) / sdlog;
  return distr::k_1_sqrt_2pi * std::exp(-0.5 * y * y) / (x * sdlog);
}

inline double plnorm(const double q, const double meanlog = 0.0, const double sdlog = 1.0) {
  if (std::isnan(q) || std::isnan(meanlog) || std::isnan(sdlog)) return q + meanlog + sdlog;
  if (sdlog < 0.0) return distr::k_nan;
  if (q > 0.0) return pnorm(std::log(q), meanlog, sdlog);
  return 0.0;
}

// ---------------------------------------------------------------------------------------------------------------------
// Uniform

inline double dunif(const double x, const double min = 0.0, const double max = 1.0) {
  if (std::isnan(x) || std::isnan(min) || std::isnan(max)) return x + min + max;
  if (max <= min) return distr::k_nan;
  if (min <= x && x <= max) return 1.0 / (max - min);
  return 0.0;
}

inline double punif(const double q, const double min = 0.0, const double max = 1.0) {
  if (std::isnan(q) || std::isnan(min) || std::isnan(max)) return q + min + max;
  if (max < min) return distr::k_nan;
  if (!std::isfinite(min) || !std::isfinite(max)) return distr::k_nan;
  if (q >= max) return 1.0;
  if (q <= min) return 0.0;
  return (q - min) / (max - min);
}

// ---------------------------------------------------------------------------------------------------------------------
// Exponential (R evaluates via scale = 1/rate)

inline double dexp(const double x, const double rate = 1.0) {
  const double scale = 1.0 / rate;
  if (std::isnan(x) || std::isnan(scale)) return x + scale;
  if (scale <= 0.0) return distr::k_nan;
  if (x < 0.0) return 0.0;
  return std::exp(-x / scale) / scale;
}

inline double pexp(const double q, const double rate = 1.0) {
  const double scale = 1.0 / rate;
  if (std::isnan(q) || std::isnan(scale)) return q + scale;
  if (scale < 0.0) return distr::k_nan;
  if (q <= 0.0) return 0.0;
  return -std::expm1(-(q / scale));
}

#ifdef RMOD_DISTR_BOOST

// ---------------------------------------------------------------------------------------------------------------------
// Special functions

// R's gamma(): NaN at 0 and negative integers (instead of poles)
inline double gamma(const double x) {
  if (std::isnan(x)) return x;
  if (x == 0.0 || (x < 0.0 && x == std::round(x))) return distr::k_nan;
  return std::tgamma(x);  // thread-safe (unlike std::lgamma, which writes the global signgam)
}

inline double digamma(const double x) {
  if (std::isnan(x)) return x;
  return boost::math::digamma(x, distr::policy());
}

// ---------------------------------------------------------------------------------------------------------------------
// Gamma (R evaluates via scale = 1/rate)

inline double dgamma(const double x, const double shape, const double rate = 1.0) {
  const double scale = 1.0 / rate;
  if (std::isnan(x) || std::isnan(shape) || std::isnan(scale)) return x + shape + scale;
  if (shape < 0.0 || scale <= 0.0) return distr::k_nan;
  if (x < 0.0) return 0.0;
  if (shape == 0.0) return (x == 0.0) ? distr::k_inf : 0.0;  // point mass at 0
  if (x == 0.0) {
    if (shape < 1.0) return distr::k_inf;
    if (shape > 1.0) return 0.0;
    return 1.0 / scale;
  }
  if (!std::isfinite(x) || !std::isfinite(shape) || !std::isfinite(scale)) return 0.0;  // density vanishes (limit cases)
  return boost::math::gamma_p_derivative(shape, x / scale, distr::policy()) / scale;
}

inline double pgamma(const double q, const double shape, const double rate = 1.0) {
  const double scale = 1.0 / rate;
  if (std::isnan(q) || std::isnan(shape) || std::isnan(scale)) return q + shape + scale;
  if (shape < 0.0 || scale <= 0.0) return distr::k_nan;
  const double z = q / scale;
  if (std::isnan(z)) return z;
  if (shape == 0.0) return (z <= 0.0) ? 0.0 : 1.0;  // point mass at 0
  if (z <= 0.0) return 0.0;
  if (!std::isfinite(z)) return 1.0;
  if (!std::isfinite(shape)) return (z < 1.0) ? distr::k_nan : 0.0;  // limit case (as in R)
  return boost::math::gamma_p(shape, z, distr::policy());
}

// ---------------------------------------------------------------------------------------------------------------------
// Beta

inline double dbeta(const double x, const double shape1, const double shape2) {
  const double a = shape1, b = shape2;
  if (std::isnan(x) || std::isnan(a) || std::isnan(b)) return x + a + b;
  if (a < 0.0 || b < 0.0) return distr::k_nan;
  if (x < 0.0 || x > 1.0) return 0.0;

  // limit cases for (a, b) leading to point masses
  if (a == 0.0 || b == 0.0 || !std::isfinite(a) || !std::isfinite(b)) {
    if (a == 0.0 && b == 0.0) return (x == 0.0 || x == 1.0) ? distr::k_inf : 0.0;  // point mass 1/2 at each of {0, 1}
    if (a == 0.0 || a / b == 0.0) return (x == 0.0) ? distr::k_inf : 0.0;          // point mass 1 at 0
    if (b == 0.0 || b / a == 0.0) return (x == 1.0) ? distr::k_inf : 0.0;          // point mass 1 at 1
    return (x == 0.5) ? distr::k_inf : 0.0;                                        // a = b = Inf: point mass 1 at 1/2
  }

  if (x == 0.0) {
    if (a > 1.0) return 0.0;
    if (a < 1.0) return distr::k_inf;
    return b;
  }
  if (x == 1.0) {
    if (b > 1.0) return 0.0;
    if (b < 1.0) return distr::k_inf;
    return a;
  }
  return boost::math::ibeta_derivative(a, b, x, distr::policy());
}

inline double pbeta(const double q, const double shape1, const double shape2) {
  const double a = shape1, b = shape2;
  if (std::isnan(q) || std::isnan(a) || std::isnan(b)) return q + a + b;
  if (a < 0.0 || b < 0.0) return distr::k_nan;
  if (q >= 1.0) return 1.0;

  // limit cases for (a, b) leading to point masses (checked before q <= 0 as in R)
  if (a == 0.0 || b == 0.0 || !std::isfinite(a) || !std::isfinite(b)) {
    if (a == 0.0 && b == 0.0) return 0.5;      // point mass 1/2 at each of {0, 1}
    if (a == 0.0 || a / b == 0.0) return 1.0;  // point mass 1 at 0
    if (b == 0.0 || b / a == 0.0) return 0.0;  // point mass 1 at 1
    return (q < 0.5) ? 0.0 : 1.0;              // a = b = Inf: point mass 1 at 1/2
  }

  if (q <= 0.0) return 0.0;
  return boost::math::ibeta(a, b, q, distr::policy());
}

// ---------------------------------------------------------------------------------------------------------------------
// Generalized Beta (as dgenbeta() and pgenbeta() in R/aaa.R)

inline double dgenbeta(const double x, const double shape1, const double shape2, const double min = 0.0, const double max = 1.0) {
  const double dens = dbeta((x - min) / (max - min), shape1, shape2) / (max - min);
  if (x < min || x > max) return 0.0;
  return dens;
}

inline double pgenbeta(const double q, const double shape1, const double shape2, const double min = 0.0, const double max = 1.0) {
  return pbeta((q - min) / (max - min), shape1, shape2);
}

#endif  // RMOD_DISTR_BOOST

// ---------------------------------------------------------------------------------------------------------------------
// Automatic differentiation (Eigen::AutoDiffScalar)
// overloads are only enabled if at least one argument is an AutoDiffScalar, all other arguments are double

#if defined(EIGEN_AUTODIFF_MODULE) || defined(EIGEN_AUTODIFF_MODULE_H)

namespace distr {

using ad_type = Eigen::AutoDiffScalar<Eigen::VectorXd>;

template <typename T>
struct is_ad : std::false_type {};

template <typename D>
struct is_ad<Eigen::AutoDiffScalar<D>> : std::true_type {};

template <typename... Ts>
constexpr bool any_ad = (is_ad<std::decay_t<Ts>>::value || ...);

template <typename T>
inline double value(const T& x) {
  if constexpr (is_ad<T>::value) {
    return static_cast<double>(x.value());
  } else {
    return static_cast<double>(x);
  }
}

// adds partial() * derivatives of x to der
// skips the chain rule for arguments that are no AutoDiffScalar or have zero derivatives (e.g. parameters passed to user functions as _T),
// like symbolic differentiation, which only applies the chain rule to arguments that depend on the variable
// (der is still sized like the derivatives of AutoDiffScalar arguments, as Eigen does not support mixing different sizes)
template <typename F, typename T>
inline void add_partial(Eigen::VectorXd& der, F&& partial, const T& x) {
  if constexpr (is_ad<T>::value) {
    const Eigen::VectorXd dx = x.derivatives();
    if (dx.size() == 0) return;
    if (der.size() == 0) der = Eigen::VectorXd::Zero(dx.size());
    if ((dx.array() == 0.0).all()) return;
    der += partial() * dx;
  }
}

// argument without (closed-form) derivative: NaN if the argument depends on a variable
// (should not happen as this is checked at compile time, see noderiv_chk() in R/distributions.R)
template <typename T>
inline void add_noderiv(Eigen::VectorXd& der, const T& x) {
  if constexpr (is_ad<T>::value) {
    const Eigen::VectorXd dx = x.derivatives();
    if (dx.size() == 0) return;
    if (der.size() == 0) der = Eigen::VectorXd::Zero(dx.size());
    if ((dx.array() == 0.0).all()) return;
    der = Eigen::VectorXd::Constant(dx.size(), k_nan);
  }
}

}  // namespace distr

#define RMOD_AD_ENABLE(...) std::enable_if_t<distr::any_ad<__VA_ARGS__>, int> = 0

// Normal

template <typename X, typename M, typename S, RMOD_AD_ENABLE(X, M, S)>
inline distr::ad_type dnorm(const X& x, const M& mean, const S& sd) {
  const double xv = distr::value(x), mv = distr::value(mean), sv = distr::value(sd);
  const double f = dnorm(xv, mv, sv);
  const double z = (xv - mv) / sv;
  Eigen::VectorXd der;
  distr::add_partial(der, [&] { return -z / sv * f; }, x);
  distr::add_partial(der, [&] { return z / sv * f; }, mean);
  distr::add_partial(der, [&] { return (z * z - 1.0) / sv * f; }, sd);
  return distr::ad_type(f, der);
}

template <typename Q, typename M, typename S, RMOD_AD_ENABLE(Q, M, S)>
inline distr::ad_type pnorm(const Q& q, const M& mean, const S& sd) {
  const double qv = distr::value(q), mv = distr::value(mean), sv = distr::value(sd);
  const double f = pnorm(qv, mv, sv);
  Eigen::VectorXd der;
  distr::add_partial(der, [&] { return dnorm(qv, mv, sv); }, q);
  distr::add_partial(der, [&] { return -dnorm(qv, mv, sv); }, mean);
  distr::add_partial(der, [&] { return dnorm(qv, mv, sv) * (mv - qv) / sv; }, sd);
  return distr::ad_type(f, der);
}

// Log-Normal

template <typename X, typename M, typename S, RMOD_AD_ENABLE(X, M, S)>
inline distr::ad_type dlnorm(const X& x, const M& meanlog, const S& sdlog) {
  const double xv = distr::value(x), mv = distr::value(meanlog), sv = distr::value(sdlog);
  const double f = dlnorm(xv, mv, sv);
  Eigen::VectorXd der;
  distr::add_partial(der, [&] { return -f * (sv * sv + std::log(xv) - mv) / (xv * sv * sv); }, x);
  distr::add_partial(der, [&] { return f * (std::log(xv) - mv) / (sv * sv); }, meanlog);
  distr::add_partial(der, [&] { return f * ((std::log(xv) - mv) * (std::log(xv) - mv) - sv * sv) / (sv * sv * sv); }, sdlog);
  return distr::ad_type(f, der);
}

template <typename Q, typename M, typename S, RMOD_AD_ENABLE(Q, M, S)>
inline distr::ad_type plnorm(const Q& q, const M& meanlog, const S& sdlog) {
  const double qv = distr::value(q), mv = distr::value(meanlog), sv = distr::value(sdlog);
  const double f = plnorm(qv, mv, sv);
  Eigen::VectorXd der;
  distr::add_partial(der, [&] { return dlnorm(qv, mv, sv); }, q);
  distr::add_partial(der, [&] { return -qv * dlnorm(qv, mv, sv); }, meanlog);
  distr::add_partial(der, [&] { return -qv * (std::log(qv) - mv) / sv * dlnorm(qv, mv, sv); }, sdlog);
  return distr::ad_type(f, der);
}

// Uniform

template <typename X, typename A, typename B, RMOD_AD_ENABLE(X, A, B)>
inline distr::ad_type dunif(const X& x, const A& min, const B& max) {
  const double xv = distr::value(x), av = distr::value(min), bv = distr::value(max);
  const double f = dunif(xv, av, bv);
  Eigen::VectorXd der;
  distr::add_partial(der, [&] { return 0.0; }, x);
  distr::add_partial(der, [&] { return f / (bv - av); }, min);
  distr::add_partial(der, [&] { return -f / (bv - av); }, max);
  return distr::ad_type(f, der);
}

template <typename Q, typename A, typename B, RMOD_AD_ENABLE(Q, A, B)>
inline distr::ad_type punif(const Q& q, const A& min, const B& max) {
  const double qv = distr::value(q), av = distr::value(min), bv = distr::value(max);
  const double f = punif(qv, av, bv);
  Eigen::VectorXd der;
  distr::add_partial(der, [&] { return dunif(qv, av, bv); }, q);
  distr::add_partial(der, [&] { return (qv - bv) / (bv - av) * dunif(qv, av, bv); }, min);
  distr::add_partial(der, [&] { return (av - qv) / (bv - av) * dunif(qv, av, bv); }, max);
  return distr::ad_type(f, der);
}

// Exponential

template <typename X, typename R, RMOD_AD_ENABLE(X, R)>
inline distr::ad_type dexp(const X& x, const R& rate) {
  const double xv = distr::value(x), rv = distr::value(rate);
  const double f = dexp(xv, rv);
  Eigen::VectorXd der;
  distr::add_partial(der, [&] { return -rv * f; }, x);
  distr::add_partial(der, [&] { return f * (1.0 / rv - xv); }, rate);
  return distr::ad_type(f, der);
}

template <typename Q, typename R, RMOD_AD_ENABLE(Q, R)>
inline distr::ad_type pexp(const Q& q, const R& rate) {
  const double qv = distr::value(q), rv = distr::value(rate);
  const double f = pexp(qv, rv);
  Eigen::VectorXd der;
  distr::add_partial(der, [&] { return dexp(qv, rv); }, q);
  distr::add_partial(der, [&] { return qv * dexp(qv, rv) / rv; }, rate);
  return distr::ad_type(f, der);
}

#ifdef RMOD_DISTR_BOOST

// Special functions

template <typename X, RMOD_AD_ENABLE(X)>
inline distr::ad_type gamma(const X& x) {
  const double xv = distr::value(x);
  const double f = gamma(xv);
  Eigen::VectorXd der;
  distr::add_partial(der, [&] { return f * digamma(xv); }, x);
  return distr::ad_type(f, der);
}

// Gamma

template <typename X, typename K, typename R, RMOD_AD_ENABLE(X, K, R)>
inline distr::ad_type dgamma(const X& x, const K& shape, const R& rate) {
  const double xv = distr::value(x), kv = distr::value(shape), rv = distr::value(rate);
  const double f = dgamma(xv, kv, rv);
  Eigen::VectorXd der;
  distr::add_partial(der, [&] { return f * ((kv - 1.0) / xv - rv); }, x);
  distr::add_partial(der, [&] { return f * (std::log(xv) + std::log(rv) - digamma(kv)); }, shape);
  distr::add_partial(der, [&] { return f * (kv / rv - xv); }, rate);
  return distr::ad_type(f, der);
}

template <typename Q, typename K, typename R, RMOD_AD_ENABLE(Q, K, R)>
inline distr::ad_type pgamma(const Q& q, const K& shape, const R& rate) {
  const double qv = distr::value(q), kv = distr::value(shape), rv = distr::value(rate);
  const double f = pgamma(qv, kv, rv);
  Eigen::VectorXd der;
  distr::add_partial(der, [&] { return dgamma(qv, kv, rv); }, q);
  distr::add_partial(der, [&] { return qv * dgamma(qv, kv, rv) / rv; }, rate);
  distr::add_noderiv(der, shape);
  return distr::ad_type(f, der);
}

// Beta

template <typename X, typename A, typename B, RMOD_AD_ENABLE(X, A, B)>
inline distr::ad_type dbeta(const X& x, const A& shape1, const B& shape2) {
  const double xv = distr::value(x), av = distr::value(shape1), bv = distr::value(shape2);
  const double f = dbeta(xv, av, bv);
  Eigen::VectorXd der;
  distr::add_partial(der, [&] { return f * ((av - 1.0) / xv - (bv - 1.0) / (1.0 - xv)); }, x);
  distr::add_partial(der, [&] { return f * (digamma(av + bv) - digamma(av) + std::log(xv)); }, shape1);
  distr::add_partial(der, [&] { return f * (digamma(av + bv) - digamma(bv) + std::log(1.0 - xv)); }, shape2);
  return distr::ad_type(f, der);
}

template <typename Q, typename A, typename B, RMOD_AD_ENABLE(Q, A, B)>
inline distr::ad_type pbeta(const Q& q, const A& shape1, const B& shape2) {
  const double qv = distr::value(q), av = distr::value(shape1), bv = distr::value(shape2);
  const double f = pbeta(qv, av, bv);
  Eigen::VectorXd der;
  distr::add_partial(der, [&] { return dbeta(qv, av, bv); }, q);
  distr::add_noderiv(der, shape1);
  distr::add_noderiv(der, shape2);
  return distr::ad_type(f, der);
}

// Generalized Beta

template <typename X, typename A, typename B, typename L, typename U, RMOD_AD_ENABLE(X, A, B, L, U)>
inline distr::ad_type dgenbeta(const X& x, const A& shape1, const B& shape2, const L& min, const U& max) {
  const double xv = distr::value(x), av = distr::value(shape1), bv = distr::value(shape2), lv = distr::value(min), uv = distr::value(max);
  const double f = dgenbeta(xv, av, bv, lv, uv);
  Eigen::VectorXd der;
  distr::add_partial(der, [&] { return f * ((av - 1.0) / (xv - lv) - (bv - 1.0) / (uv - xv)); }, x);
  distr::add_partial(der, [&] { return f * (digamma(av + bv) - digamma(av) + std::log((xv - lv) / (uv - lv))); }, shape1);
  distr::add_partial(der, [&] { return f * (digamma(av + bv) - digamma(bv) + std::log((uv - xv) / (uv - lv))); }, shape2);
  distr::add_partial(der, [&] { return f * ((av + bv - 1.0) / (uv - lv) - (av - 1.0) / (xv - lv)); }, min);
  distr::add_partial(der, [&] { return f * ((bv - 1.0) / (uv - xv) - (av + bv - 1.0) / (uv - lv)); }, max);
  return distr::ad_type(f, der);
}

template <typename Q, typename A, typename B, typename L, typename U, RMOD_AD_ENABLE(Q, A, B, L, U)>
inline distr::ad_type pgenbeta(const Q& q, const A& shape1, const B& shape2, const L& min, const U& max) {
  const double qv = distr::value(q), av = distr::value(shape1), bv = distr::value(shape2), lv = distr::value(min), uv = distr::value(max);
  const double f = pgenbeta(qv, av, bv, lv, uv);
  Eigen::VectorXd der;
  distr::add_partial(der, [&] { return dgenbeta(qv, av, bv, lv, uv); }, q);
  distr::add_partial(der, [&] { return (qv - uv) / (uv - lv) * dgenbeta(qv, av, bv, lv, uv); }, min);
  distr::add_partial(der, [&] { return (lv - qv) / (uv - lv) * dgenbeta(qv, av, bv, lv, uv); }, max);
  distr::add_noderiv(der, shape1);
  distr::add_noderiv(der, shape2);
  return distr::ad_type(f, der);
}

#endif  // RMOD_DISTR_BOOST

#undef RMOD_AD_ENABLE

#endif  // defined(EIGEN_AUTODIFF_MODULE) || defined(EIGEN_AUTODIFF_MODULE_H)

}  // namespace Rmod

#endif  // RMOD_DISTRIBUTIONS_H

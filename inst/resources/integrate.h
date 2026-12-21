// Numerical quadrature (Boost.Math Gauss-Kronrod) and Leibniz-rule automatic differentiation for Rmod models
//
// - C++ counterparts of Rmod's integrate() calls (see R/integrate.R)
// - must not call into R and must be thread-safe: evaluated in parallel loops (OpenMP)
// - must not throw: exceptions must not escape OpenMP regions (Boost.Math is used with a non-throwing error policy)
// - supports finite, semi-infinite, and doubly-infinite bounds, as well as reversed bounds (a > b)
// - if Eigen's AutoDiff module is included before this header, Rmod::integrate_ad() provides overloads for AutoDiffScalar arguments
//   (Leibniz integral rule: boundary terms -f(a)*da + f(b)*db plus 1D-seeded scalar quadratures for active extra arguments)

#ifndef RMOD_INTEGRATE_H
#define RMOD_INTEGRATE_H

#include <cmath>
#include <cstddef>
#include <limits>
#include <tuple>
#include <type_traits>
#include <utility>

#include <boost/math/quadrature/gauss_kronrod.hpp>

namespace Rmod {

namespace quad {

// central quadrature settings for C++ (reused by all integrate calls)
constexpr unsigned k_points = 15;
constexpr unsigned k_max_depth = 8;
constexpr double k_tol = 1e-10;

constexpr double k_nan = std::numeric_limits<double>::quiet_NaN();
constexpr double k_inf = std::numeric_limits<double>::infinity();

// never throw, return NaN/Inf instead (safe inside OpenMP parallel regions)
using policy = boost::math::policies::policy<
    boost::math::policies::domain_error<boost::math::policies::ignore_error>,
    boost::math::policies::pole_error<boost::math::policies::ignore_error>,
    boost::math::policies::overflow_error<boost::math::policies::ignore_error>,
    boost::math::policies::underflow_error<boost::math::policies::ignore_error>,
    boost::math::policies::evaluation_error<boost::math::policies::ignore_error>,
    boost::math::policies::rounding_error<boost::math::policies::ignore_error>,
    boost::math::policies::promote_double<false>>;

}  // namespace quad

// ---------------------------------------------------------------------------------------------------------------------
// Plain double quadrature

template <typename F>
inline double integrate(F&& f, const double a, const double b) {
  if (std::isnan(a) || std::isnan(b)) return quad::k_nan;
  if (a == b) return std::isfinite(a) ? 0.0 : quad::k_nan;
  if (a > b) {
    return -boost::math::quadrature::gauss_kronrod<double, quad::k_points, quad::policy>::integrate(
        f, b, a, quad::k_max_depth, quad::k_tol);
  }
  return boost::math::quadrature::gauss_kronrod<double, quad::k_points, quad::policy>::integrate(
      f, a, b, quad::k_max_depth, quad::k_tol);
}

// ---------------------------------------------------------------------------------------------------------------------
// Automatic differentiation (Eigen::AutoDiffScalar)

#if defined(EIGEN_AUTODIFF_MODULE) || defined(EIGEN_AUTODIFF_MODULE_H)

namespace quad {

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

template <typename T>
inline Eigen::Index deriv_size(const T& x) {
  if constexpr (is_ad<T>::value) {
    return x.derivatives().size();
  } else {
    return 0;
  }
}

// adds partial() * derivatives of x to der (skips evaluation when x is non-AD or has all-zero derivatives)
template <typename F, typename T>
inline void add_partial(Eigen::VectorXd& der, F&& partial, const T& x) {
  if constexpr (is_ad<T>::value) {
    const Eigen::VectorXd& dx = x.derivatives();
    if (dx.size() == 0) return;
    if (der.size() == 0) der = Eigen::VectorXd::Zero(dx.size());
    if ((dx.array() == 0.0).all()) return;
    der += partial() * dx;
  }
}

template <std::size_t I, std::size_t SeedIdx, typename Tuple>
inline decltype(auto) arg_or_seed(const ad_type& seed, const Tuple& tup) {
  if constexpr (I == SeedIdx) {
    return seed;
  } else {
    return value(std::get<I>(tup));
  }
}

template <std::size_t SeedIdx, typename F, typename Tuple, std::size_t... Is>
inline ad_type call_with_seed(F&& f, const double x, const ad_type& seed, const Tuple& tup, std::index_sequence<Is...>) {
  return f(x, arg_or_seed<Is, SeedIdx>(seed, tup)...);
}

// interior Leibniz terms: for each active AD argument in tup, compute one scalar quadrature using a size-1 AD seed
template <typename F, typename Tuple, std::size_t... Is>
inline void add_arg_partials(Eigen::VectorXd& der, F&& f, const double av, const double bv, const Tuple& tup, std::index_sequence<Is...>) {
  auto handle = [&](auto idx_c) {
    constexpr std::size_t I = decltype(idx_c)::value;
    const auto& arg_i = std::get<I>(tup);
    if constexpr (is_ad<std::decay_t<decltype(arg_i)>>::value) {
      const Eigen::VectorXd& d = arg_i.derivatives();
      if (d.size() == 0) return;
      if (der.size() == 0) der = Eigen::VectorXd::Zero(d.size());
      if ((d.array() == 0.0).all()) return;
      const ad_type seed(value(arg_i), Eigen::VectorXd::Ones(1));
      const double partial_i = integrate(
          [&](const double x) {
            const ad_type r = call_with_seed<I>(f, x, seed, tup, std::index_sequence<Is...>{});
            return (r.derivatives().size() > 0) ? r.derivatives()[0] : 0.0;
          },
          av, bv);
      der += partial_i * d;
    }
  };
  (handle(std::integral_constant<std::size_t, Is>{}), ...);
}

}  // namespace quad

// non-AD overload: no AutoDiffScalar among lb, ub, args...
template <typename F, typename L, typename U, typename... Args,
          std::enable_if_t<!quad::any_ad<L, U, Args...>, int> = 0>
inline double integrate_ad(F&& f, const L& lb, const U& ub, const Args&... args) {
  return integrate([&](const double x) { return f(x, args...); }, static_cast<double>(lb), static_cast<double>(ub));
}

// AD overload: at least one of lb, ub, args... is an AutoDiffScalar
template <typename F, typename L, typename U, typename... Args,
          std::enable_if_t<quad::any_ad<L, U, Args...>, int> = 0>
inline quad::ad_type integrate_ad(F&& f, const L& lb, const U& ub, const Args&... args) {
  const double av = quad::value(lb);
  const double bv = quad::value(ub);

  Eigen::Index n = 0;
  auto upd_n = [&](const auto& a) {
    const Eigen::Index sz = quad::deriv_size(a);
    if (sz > n) n = sz;
  };
  upd_n(lb);
  upd_n(ub);
  (upd_n(args), ...);

  if (std::isnan(av) || std::isnan(bv)) {
    return quad::ad_type(quad::k_nan, Eigen::VectorXd::Constant(n, quad::k_nan));
  }

  // value integral (plain double)
  const double val = integrate([&](const double x) { return f(x, quad::value(args)...); }, av, bv);

  Eigen::VectorXd der = (n > 0) ? Eigen::VectorXd::Zero(n) : Eigen::VectorXd();

  // boundary Leibniz terms: -f(a, args) * da + f(b, args) * db
  quad::add_partial(der, [&] { return -f(av, quad::value(args)...); }, lb);
  quad::add_partial(der, [&] { return f(bv, quad::value(args)...); }, ub);

  // interior Leibniz terms (if any extra argument is AD with non-zero derivatives)
  if constexpr (sizeof...(Args) > 0) {
    auto tup = std::forward_as_tuple(args...);
    quad::add_arg_partials(der, f, av, bv, tup, std::index_sequence_for<Args...>{});
  }

  return quad::ad_type(val, der);
}

#endif  // defined(EIGEN_AUTODIFF_MODULE) || defined(EIGEN_AUTODIFF_MODULE_H)

}  // namespace Rmod

#endif  // RMOD_INTEGRATE_H

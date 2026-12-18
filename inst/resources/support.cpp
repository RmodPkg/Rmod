#include "RcppEigenInclude.h"
// [[Rcpp::depends(RcppEigen)]]

#include "support.h"

Eigen::ArrayXi Rmod::which(const Eigen::ArrayXi& v1, const Eigen::ArrayXi& v2) {
  std::vector<int> result;

  for (int i = 0; i < v1.size(); ++i) {
    for (int j = 0; j < v2.size(); ++j) {
      if (v1(i) == v2(j)) {
        result.push_back(i);  // 0-based index
        break;
      }
    }
  }

  Eigen::Map<Eigen::ArrayXi> result_cast(result.data(), result.size());

  return result_cast;
}

Eigen::ArrayXi Rmod::which(const Eigen::ArrayXi& v1, const int x) {
  std::vector<int> result;

  for (int i = 0; i < v1.size(); ++i) {
    if (v1(i) == x) {
      result.push_back(i);  // 0-based index
    }
  }

  Eigen::Map<Eigen::ArrayXi> result_cast(result.data(), result.size());

  return result_cast;
}

Eigen::ArrayXi Rmod::which(const Eigen::ArrayXb& v) {
  std::vector<int> indices;
  for (int i = 0; i < v.size(); ++i) {
    if (v(i)) {
      indices.push_back(i);
    }
  }
  return Eigen::Map<Eigen::ArrayXi>(indices.data(), indices.size());
}

Eigen::ArrayXb Rmod::Rin(const std::vector<std::string>& x1, const std::vector<std::string>& x2) {
  int n1 = x1.size();
  // int n2 = x2.size();

  Eigen::ArrayXb out = Eigen::ArrayXb::Constant(n1, false);
  std::unordered_set<std::string_view> lookup(x2.begin(), x2.end());

  for (int i = 0; i < n1; i++) {
    if (lookup.find(x1[i]) != lookup.end()) {
      out[i] = true;
    }
  }

  return out;
}

Eigen::ArrayXb Rmod::rep(const Eigen::ArrayXb& x, const int n) {
  Eigen::ArrayXb out(n * x.size());

  for (int i = 0; i < n; ++i) {
    out.segment(i * x.size(), x.size()) = x;
  }
  return out;
}

std::string Rmod::str_collapse(const std::vector<std::string>& strvec, const std::string& collapse) {
  const int n = strvec.size();

  std::string out = "";

  for (int i = 0; i < n; i++) {
    out += strvec[i];
    if (i < n - 1) {
      out += collapse;
    }
  }
  return out;
}

// get number of digits of an integer
int Rmod::getdigit(const int i) {
  if (i <= 0) return 1;
  return floor(log10(i)) + 1;
}

// prints detailed information on f(x) and x in compact and non-compact view
void Rmod::print_iter(const int iter, const int stepsize, const double error, const Eigen::ArrayXd& Res, const Eigen::VectorXd& xx, const int neq, const bool dyn, const bool full, const int width) {
  const int nn = Res.size() / neq; // floor division

  const int width_per_var = 14; // e.g. ' -1.000000e+00'
  const int width_offset  = 28 + Rmod::getdigit(neq);
  const int width_offset_compact = 74;

  const int verbose_compact = std::max(1, ((width - width_offset_compact) / (2 * width_per_var))); // floor division
  const int verbose_wrap    = std::max(1, ((width - width_offset) / width_per_var)); // floor division

  std::string_view fstr, xstr;

  if (dyn) {
    fstr = "max(|f(x)|):";
    xstr = "mean(x):";
  } else {
    fstr = "       f(x):";
    xstr = "      x:";
  }

  if ((neq <= verbose_compact) || !full) {  // compact view

    Rprintf("iter: %3i  ", iter);
    if (iter == 0) {
      Rprintf("stepsize: -     ");
    } else {
      Rprintf("stepsize: 2^%-3d ", stepsize);
    }
    Rprintf(" error: % e ", error);
    if (full) {
      Rprintf(" %s ", fstr.data());
      for (int i = 0; i < neq; i++) {
        Eigen::ArrayXd tmp = Res(Eigen::seqN(i, nn, neq));
        Eigen::Index argmax;
        (tmp.abs()).maxCoeff(&argmax);
        Rprintf("% e ", tmp(argmax));
      }
      Rprintf(" %s ", xstr.data());
      for (int i = 0; i < neq; i++) {
        Eigen::ArrayXd tmp = xx(Eigen::seqN(i, nn, neq));
        Rprintf("% e ", tmp.mean());
      }
    }
    Rprintf("\n");

  } else {  // non-compact view

    Rprintf("\niter: %3i     ", iter);
    if (iter == 0) {
      Rprintf("stepsize:  -");
    } else {
      Rprintf("stepsize:  2^%-3d ", stepsize);
    }
    Rprintf("\n                 error: % e", error);

    if (full) {
      for (int i = 0; i < neq; i++) {
        if (i % verbose_wrap == 0) {
          if (i == 0) {
            Rprintf("\n           %s ", fstr.data());
          } else {
            Rprintf("\n                        ");
          }
          Rprintf("%*c%i] ", Rmod::getdigit(neq) + 2 - Rmod::getdigit(i), '[', i + 1);
        }
        Eigen::ArrayXd tmp = Res(Eigen::seqN(i, nn, neq));
        Eigen::Index argmax;
        (tmp.abs()).maxCoeff(&argmax);
        Rprintf("% e ", tmp(argmax));
      }

      for (int i = 0; i < neq; i++) {
        if (i % verbose_wrap == 0) {
          if (i == 0) {
            Rprintf("\n               %s ", xstr.data());
          } else {
            Rprintf("\n                        ");
          }
          Rprintf("%*c%i] ", Rmod::getdigit(neq) + 2 - Rmod::getdigit(i), '[', i + 1);
        }
        Eigen::ArrayXd tmp = xx(Eigen::seqN(i, nn, neq));
        Rprintf("% e ", tmp.mean());
      }
    }
    Rprintf("\n");
  }
}

Eigen::ArrayXd Rmod::hpfilter(const Eigen::ArrayXd& y, const double lambda) {
  
  int n = y.size();

  if (n < 4) return y;

  Eigen::VectorXi xxx = Eigen::VectorXi::LinSpaced(n, 0, n - 1);
  Eigen::VectorXi iR = xxx.replicate(5, 1);

  Eigen::VectorXi iC(n * 5);
  iC.setZero();

  for (int i = 0; i < 5; i++) {
    int j = i - 2;
    iC.segment(0 - std::min(0, j) + i * n, n + std::min(0, j)) = Eigen::VectorXi::LinSpaced(n + std::min(0, j), std::max(0, j), n - 1 + j);
  }

  Eigen::VectorXd iV(5 * n);

  for (int i = 0; i < n; i++) {
    iV(i + 0 * n) = lambda;
    iV(i + 1 * n) = -4 * lambda;
    iV(i + 2 * n) = 6 * lambda + 1;
    iV(i + 3 * n) = -4 * lambda;
    iV(i + 4 * n) = lambda;
  }

  // correct last two periods
  iC(5 * n - 1) = n - 1;
  iC(5 * n - 2) = n - 1;
  iC(4 * n - 1) = n - 1;

  // correct first and last two periods
  iV(0)             = 0;
  iV(1)             = 0;

  iV(0 + n)         = 0;
  iV(1 + n)         = -2 * lambda;
  iV(n - 1 + n)     = -2 * lambda;

  iV(0 + 2 * n)     = lambda + 1;
  iV(1 + 2 * n)     = 5 * lambda + 1;
  iV(n - 2 + 2 * n) = 5 * lambda + 1;
  iV(n - 1 + 2 * n) = lambda + 1;

  iV(0 + 3 * n)     = -2 * lambda;
  iV(n - 2 + 3 * n) = -2 * lambda;
  iV(n - 1 + 3 * n) = 0;

  iV(n - 2 + 4 * n) = 0;
  iV(n - 1 + 4 * n) = 0;

  // construct sparse matrix
  // step 1: construct std::vector of triplet (row index, col index, value)
  std::vector<Eigen::Triplet<double> > tripletList;
  tripletList.reserve(n * 5);
  for (int i = 0; i < 5 * n; i++) {
    tripletList.push_back(Eigen::Triplet<double>(iR(i), iC(i), iV(i)));
  }

  // step 2: fill sparse matrix from triplets
  Eigen::SparseMatrix<double> D(n, n);
  D.setFromTriplets(tripletList.begin(), tripletList.end());

  Eigen::SparseLU<Eigen::SparseMatrix<double>, Eigen::COLAMDOrdering<int> > solver;
  solver.analyzePattern(D);
  solver.factorize(D);

  return (solver.solve(y.matrix())).array();
}

Eigen::ArrayXd Rmod::hpfilter0(const Eigen::ArrayXd& y, const double lambda) { return (y - hpfilter(y, lambda)); };

double Rmod::var(const Eigen::ArrayXd& x) {
  return ((x - x.mean()) * (x - x.mean())).sum() / (x.size() - 1);
}

double Rmod::autocor(const Eigen::ArrayXd& x) {
  int x_size = x.size();
  Eigen::ArrayXd x0 = x.head(x_size - 1);
  Eigen::ArrayXd x1 = x.tail(x_size - 1);
  return ((x0 - x.mean()) * (x1 - x.mean())).sum() / (x_size - 1) / var(x);
}

Eigen::ArrayXXd Rmod::cor(const Eigen::ArrayXXd& X) {
  const int n = X.cols();
  const int m = X.rows();

  Eigen::ArrayXd X_mean(n);
  Eigen::ArrayXd X_sd(n);
  Eigen::ArrayXXd X_corr = Eigen::ArrayXXd::Zero(n, n);

  for (int i = 0; i < n; ++i) {
    X_mean[i] = X.col(i).mean();
    X_sd[i] = sqrt((X.col(i) - X_mean[i]).square().sum() / (m - 1));
  }

  for (int i = 0; i < n - 1; ++i) {
    for (int j = i + 1; j < n; ++j) {
      X_corr(i, j) = ((X.col(i) * X.col(j)).sum() - m * X_mean[i] * X_mean[j]) / ((m - 1) * X_sd[i] * X_sd[j]);
    }
  }

  Eigen::ArrayXXd X_corr_trans = X_corr.transpose();
  X_corr += X_corr_trans + Eigen::MatrixXd::Identity(n, n).array();

  return X_corr;
}

std::vector<std::string> Rmod::cvec(const std::vector<std::string>& a, const std::vector<std::string>& b) {
  std::vector<std::string> out;
  out.reserve(a.size() + b.size());

  out.insert(out.end(), a.begin(), a.end());
  out.insert(out.end(), b.begin(), b.end());

  return out;
}

std::vector<T_runshock> Rmod::createshocks(const T_varlist& varlist, const int runs) {
  const std::vector<std::string> var_names = varlist.var;
  const int var_num = varlist.nrows();

  std::vector<T_runshock> out;

  for (int i = 0; i < runs; i++) {
    T_runshock vout;

    for (int j = 0; j < var_num; j++) {
      Eigen::ArrayXd rnorm_tmp = Rcpp::as<Eigen::ArrayXd>(Rcpp::rnorm(varlist.periods[j], 0.0, varlist.sd[j]));  // Rcpp::rnorm MUST NOT BE CALLED IN PARALLEL!

      T_varshock shock_tmp = {var_names[j], varlist.rho[j], varlist.log_shock[j], varlist.periods[j], rnorm_tmp};
      vout.push_back(shock_tmp);
    }
    out.push_back(vout);
  }

  return out;
}

void Rmod::shock_imp(T_shocklist& shocklist, const std::string& var, const double rho, const double shock, const bool log_shock, const int starttime, const int duration) {
  Eigen::ArrayXd values(duration);
  for (int i = 0; i < duration; ++i) {
    values[i] = pow(rho, i);
  }
  values = values * shock;

  T_shock shock_tmp = {var, values, log_shock};
  shocklist[starttime - 1].push_back(shock_tmp);
}

void Rmod::shock_stoch(T_shocklist& shocklist, const std::string& var, const double rho, const Eigen::ArrayXd& shock, const bool log_shock, const int starttime, const int periods) {
  if (shock.size() != periods) throw std::runtime_error("Length of exogenous shocks vector has to be equal to 'periods'.");  // find different solution for parallel loop!

  for (int s = 0; s < periods; s++) {
    Rmod::shock_imp(shocklist, var, rho, shock[s], log_shock, s + starttime);
  }
}

Rcpp::List T_RunResult::convert_to_Rcpp() const {
    return Rcpp::List::create(
        Rcpp::Named("res") = Rcpp::wrap(res),
        Rcpp::Named("num_check_fails") = num_check_fails
    );
}

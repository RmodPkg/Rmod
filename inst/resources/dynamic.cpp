#include <chrono>
#ifdef _OPENMP
#include <omp.h>
#endif
#include "RcppEigenInclude.h"
// [[Rcpp::depends(RcppEigen)]]

#include "data.h"
#include "support.h"

#include "dynamic.h"

inline int rmod_thread_num() {
#ifdef _OPENMP
  return omp_get_thread_num();
#else
  return 0;
#endif
}

T_resjac ss_func(const Eigen::ArrayXd& _ins, const bool _compJac, const int& _t0, T_Rmoddata& Rmoddata);
T_resjac dyn_func(const Eigen::ArrayXd& _ins, const bool _compJac, const int _t0, T_Rmoddata& Rmoddata);

#include "static.h"

// dynsolve ------------------------------------------------------------------//

bool dyncheck(const T_Rmodctrl& Rmodctrl, const T_Rmoddata& Rmoddata) {

  const double tol = 1e-2;
  const int tend = Rmodctrl.tend;
  const std::vector<std::string>& pvars  = Rmodctrl.pvars;

  for (size_t i = 0; i < pvars.size(); ++i) {
    const int pelems = Rmoddata.pelems(pvars[i]);
    const double* raw = static_cast<const double*>(Rmoddata[pvars[i] + ".buffer"]);
    Eigen::Map<const Eigen::ArrayXXd> tmp_arr(raw, pelems, tend);
    if (((tmp_arr.col(tend - 1) - tmp_arr.col(tend - 2)).abs() > tol).any()) return false;
  }

  return true;
}

Eigen::ArrayXd dyncollect_cpp(const T_Rmodctrl& Rmodctrl, const T_Rmoddata& Rmoddata) {
  const int nendo = Rmodctrl.nendo;
  const int nlag  = Rmodctrl.nlag;
  const int nlead = Rmodctrl.nlead;
  const int tend  = Rmodctrl.tend;
  const std::vector<std::string>& pvars  = Rmodctrl.pvars;
  const std::vector<std::string>& pvars0 = Rmodctrl.pvars0;

  Eigen::ArrayXXd y(nendo, tend + nlag + nlead);

  size_t rowoffset = 0;

  for (size_t i = 0; i < pvars.size(); ++i) {

    const int pelems = Rmoddata.pelems(pvars[i]);
    const double* raw = static_cast<const double*>(Rmoddata[pvars[i] + ".buffer"]);
    Eigen::Map<const Eigen::ArrayXXd> tmp_arr(raw, pelems, tend);

    if (nlag > 0) {
      if (pelems < 2) {
        const double& tmp_dbl = *static_cast<const double*>(Rmoddata[pvars0[i]]);
        y.block(rowoffset, 0, 1, nlag).setConstant(tmp_dbl);
      } else {
        const double* raw_lag = static_cast<const double*>(Rmoddata[pvars0[i] + ".buffer"]);
        Eigen::Map<const Eigen::ArrayXXd> tmp_lag_arr(raw_lag, pelems, nlag);
        y.block(rowoffset, 0, pelems, nlag) = tmp_lag_arr.replicate(1, nlag);
      }
    }

    y.block(rowoffset, nlag, pelems, tend) = tmp_arr;

    if (nlead > 0) {
      y.block(rowoffset, nlag + tend, pelems, nlead) = tmp_arr.col(tend-1).replicate(1, nlead);
    }

    rowoffset += pelems;
  }

  Eigen::Map<Eigen::ArrayXd> yyy(y.data(), (tend + nlag + nlead) * nendo);  // reshape without copy

  return yyy;
}

void dynf(T_Rmoddata& Rmoddata,
          Eigen::ArrayXd& yyy,
          Eigen::ArrayXd& zzz,
          Eigen::ArrayXd& Res,
          Eigen::ArrayXi& Jacsp_ind_row,
          Eigen::ArrayXi& Jacsp_ind_col,
          Eigen::ArrayXd& Jacsp_ind_val,
          const int starttime,
          const int starttime_offset,
          const int lagpredet_offset,
          const int nendo,
          const int tend,
          const int nz,
          const Eigen::ArrayXXi& nzpos,
          const Eigen::ArrayXi& ind,
          const std::vector<Eigen::ArrayXi>& ind_begin_list,
          const std::vector<Eigen::ArrayXi>& ind_end_list,
          const Eigen::ArrayXi& ind_begin_offset,
          const Eigen::ArrayXi& ind_end_offset,
          const bool compJac) {

  int tt, tt_offset, nz_offset, nz_begin_n, nz_end_n;
  Eigen::ArrayXi ins_ind, ind_begin, ind_end, nz_begin, nz_end;
  Eigen::ArrayXd ins;
  Eigen::ArrayXXd outJac;
  T_resjac out;

  const Eigen::ArrayXi& nzpos0 = nzpos.col(0);
  const Eigen::ArrayXi& nzpos1 = nzpos.col(1);

  const int tt_begin = ind_begin_list.size();
  const int tt_end   = ind_end_list.size();

  const int tt_begin_offset = ind_begin_offset[tt_begin]; // 0-base

  // Periods: beginning
  if (tt_begin > 0)
    for (tt = starttime; tt < starttime + tt_begin; tt++) {
    
    tt_offset = (tt - starttime) * nendo;
    ins_ind = ind + starttime_offset + tt_offset + lagpredet_offset;
    ins = yyy(ins_ind);

    out = dyn_func(ins, compJac, tt, Rmoddata);
    Res.segment(tt_offset, nendo) = out.resid;

    if (compJac) {
      outJac     = out.jac;

      ind_begin  = ind_begin_list[tt - starttime]; // 0-base
      nz_begin   = Rmod::which(nzpos.col(1), ind_begin);
      nz_begin_n = nz_begin.size();

      nz_offset  = ind_begin_offset[tt - starttime]; // 0-base
      Jacsp_ind_row.segment(nz_offset, nz_begin_n) = nzpos0(nz_begin) + tt_offset;
      Jacsp_ind_col.segment(nz_offset, nz_begin_n) = ind(nzpos1(nz_begin)) + tt_offset;
      Jacsp_ind_val.segment(nz_offset, nz_begin_n) = nz_begin.unaryExpr(outJac);  // use unaryExpr() to index 2d array directly without reshaping
    }
  }

  // Periods: middle
  for (tt = starttime + tt_begin; tt < tend - tt_end; tt++) {
    
    tt_offset = (tt - starttime) * nendo;
    ins_ind = ind + starttime_offset + tt_offset + lagpredet_offset;
    ins = yyy(ins_ind);

    out = dyn_func(ins, compJac, tt, Rmoddata);
    Res.segment(tt_offset, nendo) = out.resid;

    if (compJac) {
      outJac    = out.jac;
      nz_offset = (tt - starttime - tt_begin) * nz + tt_begin_offset;
      Jacsp_ind_row.segment(nz_offset, nz) = nzpos0 + tt_offset;
      Jacsp_ind_col.segment(nz_offset, nz) = ind(nzpos1) + tt_offset;
      Jacsp_ind_val.segment(nz_offset, nz) = outJac;
    }
  }

  // Periods: end
  if (tt_end > 0)
  for (tt = tend - tt_end; tt < tend; tt++) {
      
      tt_offset = (tt - starttime) * nendo;
      ins_ind = ind + starttime_offset + tt_offset + lagpredet_offset;
      ins = ins_ind.unaryExpr(yyy);
      
      out = dyn_func(ins, compJac, tt, Rmoddata);
      Res.segment(tt_offset, nendo) = out.resid;

      if (compJac) {
        outJac    = out.jac;
        ind_end   = ind_end_list[tend - tt - 1]; // 0-base
        nz_end    = Rmod::which(nzpos.col(1), ind_end);
        nz_end_n  = nz_end.size();
        nz_offset = (tend - starttime - tt_begin - tt_end) * nz + tt_begin_offset + ind_end_offset[tt + tt_end - tend]; // 0-base
        Jacsp_ind_row.segment(nz_offset, nz_end_n) = nzpos0(nz_end) + tt_offset;
        Jacsp_ind_col.segment(nz_offset, nz_end_n) = ind(nzpos1(nz_end)) + tt_offset;
        Jacsp_ind_val.segment(nz_offset, nz_end_n) = nz_end.unaryExpr(outJac);  // use unaryExpr() to index 2d array directly without reshaping
      }
    }

}  // dynf

bool dynsolve_cpp(const int starttime, const int maxiter, const int maxstep, const double tol, const bool finalss, const bool logs, const std::string_view verbose, const int width, const T_Rmodctrl& Rmodctrl, T_Rmoddata& Rmoddata) {

  double error = RMOD_ERR_MAX, error2 = RMOD_ERR_MAX, error_old = RMOD_ERR_MAX;

  bool check_success = false;

  const int ss_maxiter = 200;
  const double ss_tol  = 1e-8;

  const int tend = Rmodctrl.tend;

  const int nendo   = Rmodctrl.nendo;
  //const int nvar    = Rmodctrl.nvar;
  const int nlag    = Rmodctrl.nlag;
  //const int nlead   = Rmodctrl.nlead;
  const int npredet = Rmodctrl.npredet;

  const Eigen::ArrayXi& ind = Rmodctrl.ind;

  const int ntot = nendo * (tend - starttime + 1);
  const int ntot2 = ntot - nendo;
  //const int ncont = nendo - npredet;

  const Eigen::ArrayXXi& nzpos = Rmodctrl.nzpos;
  const int nz = Rmodctrl.nz;

  const int n_ind = ind.size();
  int nztot = (tend - starttime) * nz;

  std::vector<Eigen::ArrayXi> ind_begin_list;
  std::vector<Eigen::ArrayXi> ind_end_list;
  std::vector<int> ind_begin_offset_tmp;
  std::vector<int> ind_end_offset_tmp;

  for (int tt = starttime; tt <= tend - 1; ++tt) {
      Eigen::ArrayXi ind_begin = Rmod::which((ind + nendo * (tt - starttime)) >= 0);
      int n_ind_begin = ind_begin.size();
      if (n_ind_begin == n_ind) break;
      ind_begin_list.push_back(ind_begin);
      Eigen::ArrayXi nz_begin = Rmod::which(nzpos.col(1), ind_begin);
      int nz_begin_n = nz_begin.size();
      ind_begin_offset_tmp.push_back(nz_begin_n);
      nztot -= (nz - nz_begin_n);
  }

  for (int tt = tend - 1; tt >= 1; --tt) {
    Eigen::ArrayXi ind_end = Rmod::which((ind - nendo * (tend - 1 - tt)) <= nendo - 1);
    int n_ind_end = ind_end.size();
    if (n_ind_end == n_ind) break;
    ind_end_list.push_back(ind_end);
    Eigen::ArrayXi nz_end = Rmod::which(nzpos.col(1), ind_end);
    int nz_end_n = nz_end.size();
    ind_end_offset_tmp.push_back(nz_end_n);
    nztot -= (nz - nz_end_n);
  } 
  
  Eigen::ArrayXi ind_begin_offset = Eigen::ArrayXi::Zero(ind_begin_offset_tmp.size() + 1);
  if (!ind_begin_offset_tmp.empty()) {
      std::partial_sum(ind_begin_offset_tmp.begin(), ind_begin_offset_tmp.end(), ind_begin_offset.data() + 1);
  }
  
  Eigen::ArrayXi ind_end_offset = Eigen::ArrayXi::Zero(ind_end_offset_tmp.size() + 1);
  if (!ind_end_offset_tmp.empty()) {
      std::partial_sum(ind_end_offset_tmp.rbegin(), ind_end_offset_tmp.rend(), ind_end_offset.data() + 1); // reverse iterators for rev()
  }

  // constraints
  const T_constraints& constraints = Rmodctrl.constraints;
  const int nconstr = constraints.nrows();

  const Eigen::ArrayXi& constr_var      = constraints.var;
  const Eigen::ArrayXi& constr_slack_eq = constraints.slack_eq;
  const Eigen::ArrayXd& constr_min      = constraints.min;
  const Eigen::ArrayXd& constr_max      = constraints.max;
  const Eigen::ArrayXb& sl_eq_other     = constraints.sl_eq_other;

  // compute final steady state
  if (finalss) {
    const std::vector<std::string>& pvars0 = Rmodctrl.pvars0;
    const std::vector<std::string>& vars0  = Rmodctrl.vars0;
    Eigen::ArrayXd x0ss(vars0.size());

    int x0ss_offset = 0;

    for (auto& pvar0 : pvars0) {
      int pelems = Rmoddata.pelems(pvar0);

      if (pelems < 2) {
        const double& tmp_dbl = *static_cast<const double*>(Rmoddata[pvar0]);
        x0ss(x0ss_offset++) = tmp_dbl;
      } else {
        const double* raw = static_cast<const double*>(Rmoddata[pvar0 + ".buffer"]);
        Eigen::Map<const Eigen::ArrayXd> tmp(raw, pelems);
        x0ss(Eigen::seqN(x0ss_offset, pelems)) = tmp;
        x0ss_offset += pelems;
      }
    }

    ss_cpp(tend, x0ss, constraints, ss_maxiter, maxstep, ss_tol, logs, verbose, width, Rmoddata);
  }

  Eigen::ArrayXb Jac_update_allowed = Eigen::ArrayXb::Constant(nconstr * (tend - 1), true);
  Eigen::ArrayXd yyy = dyncollect_cpp(T_Rmodctrl(Rmodctrl), Rmoddata);

  // removes all before starttime, leads, lags, predets in first (starttime) period and controls in tend
  const int lagpredet_offset = nlag * nendo + npredet;
  const int starttime_offset = (starttime - 1) * nendo;
  Eigen::ArrayXi yyy_ind = Eigen::ArrayXi::LinSpaced((tend - 1) * nendo - starttime_offset, 1 + starttime_offset, (tend - 1) * nendo) + lagpredet_offset - 1;

  Eigen::ArrayXd zzz = yyy(yyy_ind);
  Eigen::ArrayXd zzz_old, Res_old, Res_temp;

  // create Jacobian and Resids
  Eigen::ArrayXd Res(ntot2);

  Eigen::ArrayXi Jacsp_ind_row(nztot);
  Eigen::ArrayXi Jacsp_ind_col(nztot);
  Eigen::ArrayXd Jacsp_ind_val(nztot);

  // in R: kronecker(1:(tend-starttime)-1, nendo)
  const Eigen::ArrayXi nconst_offset = (Eigen::KroneckerProduct<Eigen::VectorXi, Eigen::VectorXi>(Eigen::VectorXi::LinSpaced(tend - starttime, 0, tend - starttime - 1), Eigen::ArrayXi::Constant(1, nendo))).array();

  Eigen::ArrayXi constr_offset;
  Eigen::ArrayXb slack_oth;

  if (nconstr > 0) {
    slack_oth = Rmod::rep(sl_eq_other, tend - 1);
    constr_offset = Eigen::KroneckerProduct<Eigen::VectorXi, Eigen::VectorXi>(Eigen::VectorXi::LinSpaced(tend - starttime, 0, tend - starttime - 1), Eigen::ArrayXi::Constant(1, nconstr));
  }

  int iter = 0;

  if ((verbose == "full") || (verbose == "medium")) Rcpp::Rcout << "Computing transition using Newton's method on stacked equation system (C++):\n";

  auto start_time = std::chrono::high_resolution_clock::now();

  while (true) {
    iter++;

    // dynf call: updates Res and Jacsp_ind_*
    dynf(Rmoddata,
         yyy,
         zzz,
         Res,
         Jacsp_ind_row,
         Jacsp_ind_col,
         Jacsp_ind_val,
         starttime,
         starttime_offset,
         lagpredet_offset,
         nendo,
         tend,
         nz,
         nzpos,
         ind,
         ind_begin_list,
         ind_end_list,
         ind_begin_offset,
         ind_end_offset,
         true);  // compJac = true

    Res_temp = Res;

    if (nconstr > 0) {
      for (int jj = 0; jj < nconstr; jj++) {
        Eigen::ArrayXi ind_var = constr_var[jj] + nconst_offset;
        int equ_offset = constr_slack_eq[jj] - constr_var[jj];
        Eigen::ArrayXi ind_equ = ind_var + equ_offset;

        Eigen::ArrayXd dmin = constr_min[jj] - zzz(ind_var);
        Eigen::ArrayXd dmax = constr_max[jj] - zzz(ind_var);

        Res_old = Res_temp(ind_equ);

        Res(ind_equ) = (Res_old.max(dmin)).min(dmax);

        Eigen::ArrayXb Res_old_less_dmin = Res_old < dmin;
        Eigen::ArrayXb Res_old_more_dmax = Res_old > dmax;

        Eigen::ArrayXb Jac_subset = Jac_update_allowed(constr_offset + jj);

        Eigen::ArrayXb ind_bind = (Res_old_less_dmin + Res_old_more_dmax) * Jac_subset;  // + = or, * = and
        Eigen::ArrayXi ind_var_ind_bind = ind_var(Rmod::which(ind_bind));

        for (auto ii : ind_var_ind_bind) {
          Eigen::ArrayXi temp_row_pos = Rmod::which(Jacsp_ind_row, ii + equ_offset);
          int min_temp_row_pos = temp_row_pos.minCoeff();
          Jacsp_ind_val(temp_row_pos) = 0.0;
          Jacsp_ind_col(min_temp_row_pos) = ii;  // use first deleted entry
          Jacsp_ind_val(min_temp_row_pos) = -1.0;
        }
      }
    }

    // create Jacobian
    std::vector<Eigen::Triplet<double>> tripletList;
    tripletList.reserve(nztot);
    for (int i = 0; i < nztot; i++) {
      tripletList.push_back(Eigen::Triplet<double>(Jacsp_ind_row(i), Jacsp_ind_col(i), Jacsp_ind_val(i)));
    }

    Eigen::SparseMatrix<double> Jac(ntot2, ntot2);
    Jac.setFromTriplets(tripletList.begin(), tripletList.end());

    error = Res.hasNaN() ? std::numeric_limits<double>::quiet_NaN() : Res.abs().maxCoeff();

    if (logs) {
      Rcpp::Environment globenv = Rcpp::Environment::global_env();
      if (!globenv.exists("Rmodlog")) globenv["Rmodlog"] = Rcpp::new_env();
      Rcpp::Environment Rmodlog = globenv["Rmodlog"];
      Rcpp::List RmodlogList = Rcpp::List::create(Rcpp::Named("Jacsp_ind_row")      = Rcpp::wrap(Jacsp_ind_row),
                                                  Rcpp::Named("Jacsp_ind_col")      = Rcpp::wrap(Jacsp_ind_col),
                                                  Rcpp::Named("Jacsp_ind_val")      = Rcpp::wrap(Jacsp_ind_val),
                                                  Rcpp::Named("Res")                = Rcpp::wrap(Res),
                                                  Rcpp::Named("x")                  = Rcpp::wrap(zzz),
                                                  Rcpp::Named("Jac_update_allowed") = Jac_update_allowed,  // what if nconstr == 0??
                                                  Rcpp::Named("error")              = Rcpp::wrap(error));
      Rmodlog["Cpp_iter_" + std::to_string(iter - 1)] = RmodlogList;
    }

    if ((verbose == "full") || (verbose == "medium")) {
      if (iter == 1) {
        Rmod::print_iter(0, 0, error, Res, zzz, nendo, true, verbose == "full", width);
      }
    }

    if (!std::isfinite(error)) {
      throw std::runtime_error("Transition: No convergence! Non-finite error!\n");
    }

    if (error < tol) {
      check_success = dyncheck(Rmodctrl, Rmoddata);
      if ((verbose == "full") || (verbose == "medium") || (verbose == "short")) {
        cpp_message("Transition: Convergence!\n");
      }
      break;
    }

    if (iter > maxiter) {
      throw std::runtime_error("Transition: No convergence! Maximum iterations reached!\n");
    }

    // Newton update of guess
    Eigen::SparseLU<Eigen::SparseMatrix<double>, Eigen::COLAMDOrdering<int>> solver;
    solver.analyzePattern(Jac);
    solver.factorize(Jac);

    Eigen::ArrayXd dzzz = -solver.solve(Res.matrix());

    error_old = RMOD_ERR_MAX;
    zzz_old = zzz;

    double step = 1.0;  // reset step-size
    int s2 = 0;

    for (int s = 1; s <= maxstep; s++) {
      zzz = zzz_old + step * dzzz;
      yyy(yyy_ind) = zzz;

      // dynf(compJac = FALSE)
      dynf(Rmoddata,
           yyy,
           zzz,
           Res,
           Jacsp_ind_row,
           Jacsp_ind_col,
           Jacsp_ind_val,
           starttime,
           starttime_offset,
           lagpredet_offset,
           nendo,
           tend,
           nz,
           nzpos,
           ind,
           ind_begin_list,
           ind_end_list,
           ind_begin_offset,
           ind_end_offset,
           false);  // compJac = false

      Res_temp = Res;

      if (nconstr > 0) {
        for (int jj = 0; jj < nconstr; jj++) {
          Eigen::ArrayXi ind_var = constr_var[jj] + nconst_offset;
          int equ_offset = constr_slack_eq[jj] - constr_var[jj];
          Eigen::ArrayXi ind_equ = ind_var + equ_offset;

          Eigen::ArrayXd dmin = constr_min[jj] - zzz(ind_var);
          Eigen::ArrayXd dmax = constr_max[jj] - zzz(ind_var);

          Res_old = Res_temp(ind_equ);

          Res(ind_equ) = (Res_old.max(dmin)).min(dmax);

          Eigen::ArrayXb Res_old_less_dmin = Res_old < dmin;
          Eigen::ArrayXb Res_old_more_dmax = Res_old > dmax;
          Eigen::ArrayXb slack_subset = slack_oth(constr_offset + jj);

          Eigen::ArrayXb n_ind_bind = !((Res_old_less_dmin + Res_old_more_dmax) * slack_subset);  // + = or, * = and
          Jac_update_allowed(constr_offset + jj) = n_ind_bind;
        }
      }

      s2 = s;
      error2 = Res.hasNaN() ? std::numeric_limits<double>::quiet_NaN() : Res.abs().maxCoeff();
      if (std::isfinite(error2) && (error2 < error)) break;
      if (std::isfinite(error2) && (error2 > error_old)) {
        step *= 2.0;
        break;
      }
      error_old = error2;
      if (!std::isfinite(error_old)) error_old = RMOD_ERR_MAX;
      step /= 2.0;
    }

    if ((verbose == "full") || (verbose == "medium")) {
      Rmod::print_iter(iter, -(s2 - 1), error2, Res, zzz, nendo, true, verbose == "full", width);
    }

  }  // while

  auto stop_time = std::chrono::high_resolution_clock::now();
  auto dur = std::chrono::duration_cast<std::chrono::duration<double>>(stop_time - start_time);
  if ((verbose == "full") || (verbose == "medium")) Rprintf("Elapsed time: %.4f secs.\n\n", dur.count());

  return(check_success);
}

// extended path -------------------------------------------------------------//

void update_exo(Eigen::Map<Eigen::ArrayXd>& exovar, const int starttime, const Eigen::ArrayXd& shock_values, const bool log_shock) {
  const int nn = shock_values.size();
  const int mm = exovar.size();
  const int ll = std::min(nn, mm - starttime + 1);

  if (!log_shock) {
    for (int i = 0; i < ll; ++i) {
      exovar(starttime - 1 + i) += shock_values[i];
    }
  } else {
    for (int i = 0; i < ll; ++i) {
      exovar(starttime - 1 + i) = exp(log(exovar(starttime - 1 + i)) + shock_values[i]);
    }
  }
}

void update_exo_name(const std::string_view varname, const int starttime, const Eigen::ArrayXd& shock_values, const bool log_shock, T_Rmoddata& Rmoddata) {

  const int pelems = Rmoddata.pelems(varname);

  if (pelems > 1) {
    throw std::runtime_error(std::string(varname) + " is a multi-dimensional variable, which is currently not supported for shocks.");
  }

  const int& tend = *static_cast<const int*>(Rmoddata["tend"]);
  double* raw = static_cast<double*>(Rmoddata[std::string(varname) + ".buffer"]);
  Eigen::Map<Eigen::ArrayXd> tmp_var(raw, tend);
  update_exo(tmp_var, starttime, shock_values, log_shock);
}

int extendpath_cpp(const T_shocklist& shocklist,
                    const int maxiter,
                    const int maxstep,
                    const double tol,
                    const std::string_view verbose,
                    const int width,
                    const T_Rmodctrl& Rmodctrl,
                    T_Rmoddata& Rmoddata) {
  const std::vector<std::string>& exovars_names = Rmodctrl.exovars;

  bool check_success = false;
  int num_check_fails = 0;

  const int shock_length = shocklist.size();
  int shock_count = 0;
  int num_shocks = 0;

  const int extendpath_starttime = 1; // hardcoded, could be passed
  const int extendpath_starttime0 = extendpath_starttime - 1; // for indexing

  for (const auto& shocktt : shocklist) {
    if (shocktt.size() > 0) num_shocks++;
  }

  if ((shock_length > 0) && (shocklist[0].size() == 0)) num_shocks++; // 1st period is always simulated

  const int num_dig = Rmod::getdigit(num_shocks);

  if ((verbose == "full") || (verbose == "medium")) {
    Rprintf("Solving extended path (C++):\n");
  }

  std::string dynverbose = "error_only";
  if (verbose == "full") dynverbose = "full";

  auto start_time = std::chrono::high_resolution_clock::now();

  for (int s = 0; s < shock_length; ++s) {

    T_shocktt current_time = shocklist[s];

    if ((s > extendpath_starttime0) && (current_time.size() == 0)) continue;

    shock_count++;
    int starttime = s + 1;

    for (const auto& current_shock : current_time) {
      const std::string_view shock_var = current_shock.var;

      bool shock_var_found = false;

      for (const auto& var : exovars_names) {
        if (var == shock_var) shock_var_found = true;
      }

      if (!shock_var_found) throw std::runtime_error(std::string(shock_var) + " is not a valid exogenous variable.");
      update_exo_name(shock_var, starttime, current_shock.values, current_shock.log_shock, Rmoddata);
    }

    if (verbose == "full") Rprintf("time = %i\n", starttime);

    const bool finalss = true;
    const bool logs    = false;

    check_success = dynsolve_cpp(starttime, maxiter, maxstep, tol, finalss, logs, dynverbose, width, Rmodctrl, Rmoddata);
    if (!check_success) num_check_fails++;

    if (verbose == "medium") {
      Rcpp::Rcout << "\rForward solutions computed: [" << std::setw(num_dig) << std::setfill(' ') << shock_count << "/" << std::setw(num_dig) << std::setfill(' ') << num_shocks << "]";
    }
  }

  if ((verbose == "full") || (verbose == "medium")) {
    cpp_message("\nExtended path computed!\n");
  }

  auto stop_time = std::chrono::high_resolution_clock::now();
  auto dur = std::chrono::duration_cast<std::chrono::duration<double>>(stop_time - start_time);
  if ((verbose == "full") || (verbose == "medium")) Rprintf("Elapsed time: %.4f secs.\n\n", dur.count());

  return num_check_fails;
}

// stochsim ------------------------------------------------------------------//

T_RunResult singlerun(const T_runshock& shocks,
                      const int periods,
                      const bool use_logs,
                      const bool use_hpfilter,
                      const double hpfilter_lambda,
                      const int maxiter,
                      const int maxstep,
                      const double tol,
                      const T_Rmodctrl& Rmodctrl,
                      T_Rmoddata& Rmoddata) {
  
  T_shocklist shocklist(periods);

  // loop through shock variables
  for (auto& tmp_shock : shocks) {
    Rmod::shock_stoch(shocklist, tmp_shock.var, tmp_shock.rho, tmp_shock.shock, tmp_shock.log_shock, 1, tmp_shock.periods);
  }

  int num_check_fails = 0;
  bool extendpath_success = false;
  const int width = 80; // unused when verbose == "error_only"

  try {
    const int extendpath_fails = extendpath_cpp(shocklist, maxiter, maxstep, tol, "error_only", width, Rmodctrl, Rmoddata);
    num_check_fails += extendpath_fails;
    extendpath_success = true;
  } catch (...) {}

  const std::vector<std::string>& endovars_names = Rmodctrl.vars;
  const std::vector<std::string>& exovars_names = Rmodctrl.exovars;
  const int nn = endovars_names.size() + exovars_names.size();
  const std::vector<std::string> var_names = Rmod::cvec(endovars_names, exovars_names);

  const std::vector<std::string>& endopvars_names = Rmodctrl.pvars;
  const std::vector<std::string>& exopvars_names = Rmodctrl.exopvars;
  const int nnp = endopvars_names.size() + exopvars_names.size();
  const std::vector<std::string> pvar_names = Rmod::cvec(endopvars_names, exopvars_names);

  Eigen::ArrayXXd out(nn + 2, nn);

  if (extendpath_success) {

    Eigen::ArrayXXd outvars(nn, periods);

    int rowoffset = 0;

    for (int i = 0; i < nnp; ++i) {
      const int pelems = Rmoddata.pelems(pvar_names[i]);
      const double* raw = static_cast<const double*>(Rmoddata[pvar_names[i] + ".buffer"]);
      Eigen::Map<const Eigen::ArrayXXd> tmp_arr(raw, pelems, periods);
      outvars.block(rowoffset, 0, pelems, periods) = tmp_arr;
      rowoffset += pelems;
    }

    if (use_logs) {
      outvars = outvars.log();
    }

    if (use_hpfilter) {
      for (int i = 0; i < nn; i++) {
        outvars.row(i) = Rmod::hpfilter0(outvars.row(i), hpfilter_lambda);
      }
    }

    for (int i = 0; i < nn; i++) {
      out(0, i) = sqrt(Rmod::var(outvars.row(i)));
      out(1, i) = Rmod::autocor(outvars.row(i));
    }

    out.block(2, 0, nn, nn) = Rmod::cor(outvars.transpose());

  } else {

    out.setConstant(std::numeric_limits<double>::quiet_NaN());

  }

  return T_RunResult{std::move(out), num_check_fails};
}

T_stochsim stochsim_cpp(const T_varlist& varlist, const int runs, const bool use_logs, const bool use_hpfilter, const double hpfilter_lambda,
                        const int nworkers, const int maxiter, const int maxstep, const double tol, const std::string_view verbose, const T_Rmodctrl& Rmodctrl, T_Rmoddata& Rmoddata) {
  int nworkers2 = (runs < nworkers) ? runs : nworkers;

#ifndef _OPENMP
  if (nworkers2 > 1) {
    if (verbose != "error_only") {
      cpp_message("OpenMP is not available: using 1 worker instead of " + std::to_string(nworkers2) + ".\n");
    }
    nworkers2 = 1;
  }
#endif

  if ((verbose == "full") || (verbose == "medium")) Rprintf("Stochastic simulation of %d %s using %d %s (C++):\n\n", runs, (runs > 1) ? "runs" : "run", nworkers2, (nworkers2 > 1) ? "workers" : "worker");

  const std::vector<std::string> shock_names = varlist.var;

  //const int tend                                = Rmodctrl.tend;
  const std::vector<std::string>& endovars_names = Rmodctrl.vars;
  const std::vector<std::string>& exovars_names  = Rmodctrl.exovars;
  const std::vector<std::string> vars_names      = Rmod::cvec(endovars_names, exovars_names);
  const Eigen::ArrayXb invalid_names             = !Rmod::Rin(shock_names, exovars_names);

  if (invalid_names.any()) {
    const Eigen::ArrayXi invalid_index = Rmod::which(invalid_names);

    std::vector<std::string> str_subset;

    for (size_t index : invalid_index) {
      if (index >= 0 && index < shock_names.size()) {
        str_subset.push_back(shock_names[index]);
      }
    }

    const std::string invalid_names_collapse = Rmod::str_collapse(str_subset);
    throw std::runtime_error(invalid_names_collapse + ": not a valid exogenous variable.");
  }

  const int nn = endovars_names.size() + exovars_names.size();

  std::vector<T_runshock> shocks = Rmod::createshocks(varlist, runs);

  const int periods = varlist.periods.maxCoeff();

  std::vector<T_RunResult> out(runs);

  int counter = 0;

  std::chrono::steady_clock::time_point t_start, t_end;
  t_start = std::chrono::steady_clock::now();
  std::chrono::duration<double> t_duration;

  auto pretty_time = [](int seconds) -> std::string {
    int hours = seconds / 3600;
    seconds %= 3600;
    int minutes = seconds / 60;
    seconds %= 60;

    std::string out;

    if (hours > 0) {
      out = std::to_string(hours) + "h " + std::to_string(minutes) + "m " + std::to_string(seconds) + "s          ";
    } else if (minutes > 0) {
      out = std::to_string(minutes) + "m " + std::to_string(seconds) + "s           ";
    } else {
      out = std::to_string(seconds) + "s          ";
    }

    return out;
  };

  auto progbar = [](double percent) -> std::string {
    int length = 50;
    int done = static_cast<int>(std::round(percent / 100 * length));
    int not_done = length - done;

    return std::string(done, '#') + std::string(not_done, '-');
  };

#ifdef _OPENMP
#pragma omp parallel for num_threads(nworkers2) schedule(static)
#endif
  for (int i = 0; i < runs; i++) {
    T_Rmoddata Rmoddata_copy = Rmoddata;

    if (rmod_thread_num() == 0) {
      if ((counter == 0) && ((verbose == "full") || (verbose == "medium"))) {
        Rcpp::Rcout << "  [" << progbar(0.0) << "] 0 % ~calculating" << std::flush;
      }
    }

    out[i] = singlerun(shocks[i], periods, use_logs, use_hpfilter, hpfilter_lambda, maxiter, maxstep, tol, Rmodctrl, Rmoddata_copy);

    if (rmod_thread_num() == 0) {
      t_end = std::chrono::steady_clock::now();
      t_duration = t_end - t_start;
      counter++;
      double finished = std::min(static_cast<double>(counter * nworkers2) / runs, 1.0) * 100.0;
      double remain = t_duration.count() / finished * (100.0 - finished);
      if (((verbose == "full") || (verbose == "medium"))) Rcpp::Rcout << "\r  [" << progbar(finished) << "] " << static_cast<int>(finished) << "% ~" << pretty_time(static_cast<int>(remain)) << std::flush;
    }
  }

  if (((verbose == "full") || (verbose == "medium"))) Rcpp::Rcout << "\r  [" << progbar(100.0) << "] 100% elapsed=" << pretty_time(static_cast<int>(t_duration.count())) << std::endl;

  Eigen::ArrayXXd outmean = Eigen::ArrayXXd::Zero(nn + 2, nn);
  int num_sims_excluded = 0;
  int num_sims_included = 0;

  for (const auto& r : out) {
    if (r.res.allFinite()) {
      outmean += r.res;
      num_sims_included++;
    } else {
      num_sims_excluded++;
    }
  }
  
  if (num_sims_included > 0) {
    outmean /= static_cast<double>(num_sims_included);
  } else {
    outmean.setConstant(std::numeric_limits<double>::quiet_NaN());
  }
  
  Eigen::ArrayXd out_sd      = outmean.row(0);
  Eigen::ArrayXd out_autocor = outmean.row(1);
  Eigen::ArrayXXd out_cor    = outmean.block(2, 0, nn, nn);

  const int num_check_fails = std::accumulate(out.begin(), out.end(), 0,
                       [](int sum, const T_RunResult& r) { return sum + r.num_check_fails; });

  if ((verbose == "full") || (verbose == "medium")) cpp_message("\nStochastic simulation finished!\n");

  return T_stochsim(out_sd, out_autocor, out_cor, vars_names, num_sims_excluded, num_check_fails);
}

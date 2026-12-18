#ifndef RMOD_DYNAMIC_H
#define RMOD_DYNAMIC_H

bool dynsolve_cpp(const int starttime, const int maxiter, const int maxstep, const double tol, const bool finalss, const bool logs,
                  const std::string_view verbose, const int width, const T_Rmodctrl& Rmodctrl, T_Rmoddata& Rmoddata);

int extendpath_cpp(const T_shocklist& shocklist, const int maxiter, const int maxstep, const double tol, const std::string_view verbose, const int width, const T_Rmodctrl& Rmodctrl, T_Rmoddata& Rmoddata);

T_stochsim stochsim_cpp(const T_varlist& varlist, const int runs, const bool use_logs, const bool use_hpfilter, const double hpfilter_lambda,
                        const int nworkers, const int maxiter, const int maxstep, const double tol, const std::string_view verbose, const T_Rmodctrl& Rmodctrl, T_Rmoddata& Rmoddata);

#endif  // RMOD_DYNAMIC_H

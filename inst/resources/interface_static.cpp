#include "RcppEigenInclude.h"
// [[Rcpp::depends(RcppEigen)]]

#include "data.h"
#include "support.h"
#include "static.h"
#include "interface_static.h"

// entry point function for ss() from R (passes data from R to C++ and back)
void ssC(const int tt, const Eigen::ArrayXd& x0, const Rcpp::DataFrame& constraints, const int maxiter, const int maxstep, const double tol, const bool logs,
         const std::string& verbose, const int width, Rcpp::List& InData) {
  T_Rmoddata Rmoddata = T_Rmoddata(InData);

  ss_cpp(tt, x0, T_constraints(constraints), maxiter, maxstep, tol, logs, verbose, width, Rmoddata);

  Rmoddata.toRcppList(InData);
}

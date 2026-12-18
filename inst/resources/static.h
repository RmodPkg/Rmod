#ifndef RMOD_STATIC_H
#define RMOD_STATIC_H

void ss_cpp(const int tt, const Eigen::ArrayXd& ins, const T_constraints& constraints, const int maxiter, const int maxstep, const double tol, const bool logs,
            const std::string_view verbose, const int width, T_Rmoddata& Rmoddata);

#endif  // RMOD_STATIC_H

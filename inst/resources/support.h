#ifndef RMOD_SUPPORT_H
#define RMOD_SUPPORT_H

// some debugging macros
#define _OK  Rcpp::Rcout << "[" << __FILE__ << "] line " << __LINE__ << ": OK" << std::endl;
#define _OK2 Rcpp::Rcout << "[" << __FILE__ << "] line " << __LINE__ << ": OK2" << std::endl; std::this_thread::sleep_for(std::chrono::seconds(1));
#define _PRINT(X) Rcpp::Rcout << (#X) << " = " << (X) << std::endl;
#define _EXPORT(X) Rcpp::Environment::global_env()[(#X)] = (X);

#define RMOD_ERR_MAX std::numeric_limits<double>::infinity()

inline void cpp_message(std::string msg) {
  Rcpp::Function message("message");
  message(msg);
}

// define alias for boolean vector in Eigen
namespace Eigen {
using ArrayXb = Eigen::Array<bool, Eigen::Dynamic, 1>;
}

class T_constraints {

public:
  Eigen::ArrayXi var;
  Eigen::ArrayXi slack_eq;
  Eigen::ArrayXd min;
  Eigen::ArrayXd max;
  Eigen::ArrayXb sl_eq_other;

  T_constraints() = default;

  // Constructor that takes an Rcpp::DataFrame
  T_constraints(const Rcpp::DataFrame df) {

    if (df.nrows() == 0) {

      var         = Eigen::ArrayXi(0);
      slack_eq    = Eigen::ArrayXi(0);
      min         = Eigen::ArrayXd(0);
      max         = Eigen::ArrayXd(0);
      sl_eq_other = Eigen::ArrayXb(0);

    } else if (!df.containsElementNamed("var")      ||
      !df.containsElementNamed("slack.eq") ||
      !df.containsElementNamed("min")      ||
      !df.containsElementNamed("max")      ||
      !df.containsElementNamed("slack.oth")) {

      throw std::runtime_error("Missing fields in Rcpp::DataFrame object for constructing T_constraints.");

    } else {

      var         = Rcpp::as<Eigen::ArrayXi>(df["var"]) - 1;           // indexation starts with 0
      slack_eq    = Rcpp::as<Eigen::ArrayXi>(df["slack.eq"]) - 1;      // indexation starts with 0
      min         = Rcpp::as<Eigen::ArrayXd>(df["min"]);
      max         = Rcpp::as<Eigen::ArrayXd>(df["max"]);
      sl_eq_other = Rcpp::as<Eigen::ArrayXb>(df["slack.oth"]);

    }
  }

  int nrows() const {
    return var.size();
  }

};

class T_Rmodctrl {

public:

  int nendo;
  int nvar;
  int nlag;
  int nlead;
  int npredet;
  int tend;
  int nz;

  Eigen::ArrayXi ind;

  Eigen::ArrayXXi nzpos;

  std::vector<std::string> vars;
  std::vector<std::string> vars0;
  std::vector<std::string> pvars;
  std::vector<std::string> pvars0;
  std::vector<std::string> exovars;
  std::vector<std::string> exopvars;
  std::vector<std::string> x0ss;

  T_constraints constraints;

  T_Rmodctrl(const Rcpp::List Rmodctrl) {

    const Rcpp::List& Rmodctrl_dynsolve   = Rmodctrl["dynsolve"];
    const Rcpp::List& Rmodctrl_dyncollect = Rmodctrl["dyncollect"];
    const Rcpp::List& Rmodctrl_guess      = Rmodctrl["guess"];

    nendo   = Rmodctrl_dynsolve["nendo"];
    nlag    = Rmodctrl_dynsolve["nlag"];
    nlead   = Rmodctrl_dynsolve["nlead"];
    npredet = Rmodctrl_dynsolve["npredet"];
    tend    = Rmodctrl["tend"];
    nz      = Rmodctrl_dynsolve["nz"];

    ind      = Rcpp::as<Eigen::ArrayXi>(Rmodctrl_dynsolve["ind"]) - 1;        // indexing start with 0

    nzpos    = Rcpp::as<Eigen::ArrayXXi>(Rmodctrl_dynsolve["nzpos"]) - 1;        // indexing start with 0

    vars     = Rcpp::as< std::vector<std::string> >(Rmodctrl_dyncollect["vars"]);
    vars0    = Rcpp::as< std::vector<std::string> >(Rmodctrl_dyncollect["vars0"]);
    pvars    = Rcpp::as< std::vector<std::string> >(Rmodctrl_dyncollect["pvars"]);
    pvars0   = Rcpp::as< std::vector<std::string> >(Rmodctrl_dyncollect["pvars0"]);
    exovars  = Rcpp::as< std::vector<std::string> >(Rmodctrl_dyncollect["exovars"]);
    exopvars = Rcpp::as< std::vector<std::string> >(Rmodctrl_dyncollect["exopvars"]);
    x0ss     = Rcpp::as< std::vector<std::string> >(Rmodctrl_guess["x0ss"]);

    nvar     = vars.size();

    if (Rmodctrl_dynsolve.containsElementNamed("bounds")) {
      const Rcpp::DataFrame& tmp_bounds = Rcpp::wrap(Rmodctrl_dynsolve["bounds"]);
      constraints = T_constraints(tmp_bounds);
    } else {
      constraints = T_constraints(Rcpp::DataFrame::create()); // empty data frame
    }
  }
};

class T_varlist {

public:
  std::vector<std::string> var;
  Eigen::ArrayXd rho;
  Eigen::ArrayXd sd;
  Eigen::ArrayXb log_shock;
  Eigen::ArrayXi periods;

  T_varlist(const Rcpp::DataFrame varlist) {

    var     = Rcpp::as< std::vector<std::string> > (varlist.attr("row.names"));
    rho     = Rcpp::as< Eigen::ArrayXd > (varlist["rho"]);
    sd      = Rcpp::as< Eigen::ArrayXd > (varlist["sd"]);
    log_shock  = Rcpp::as< Eigen::ArrayXb > (varlist["log_shock"]);
    periods = Rcpp::as< Eigen::ArrayXi > (varlist["periods"]);

  }

  int nrows() const {
    return var.size();
  }

};

// shock per variable
struct T_varshock {

  std::string var;
  double rho = 0.0;
  bool log_shock = false;
  int periods = 0;
  Eigen::ArrayXd shock;

};

// shock per run
using T_runshock = std::vector<T_varshock>;

// (evaluated) shock per variable
struct T_shock {

  std::string var;
  Eigen::ArrayXd values;
  bool log_shock;

};

// shocks per tt
using T_shocktt = std::vector<T_shock>;

// std::vector<T_shocktt> with additional constructor from Rcpp::List (when called via extendpath_C)
class T_shocklist : public std::vector<T_shocktt> {
public:

  explicit T_shocklist(int n) {
    this->resize(n);
  }

  // expects named arguments of outer list of type "tt_10" (converted to 10)
  explicit T_shocklist(const Rcpp::List& outerList) {

    if (outerList.size() == 0) return;

    Rcpp::CharacterVector nms = outerList.names();

    // find max tt to know size
    int max_tt = 0;
    std::vector<int> tt_indices(outerList.size());
    for (int i = 0; i < outerList.size(); ++i) {
      std::string nm = Rcpp::as<std::string>(nms[i]);
      int tt = std::stoi(nm.substr(3)); // remove "tt_" and convert
      tt_indices[i] = tt;
      if (tt > max_tt) max_tt = tt;
    }

    this->resize(max_tt);

    for (int i = 0; i < outerList.size(); ++i) {
      int tt = tt_indices[i];
      Rcpp::List middleList = outerList[i];
      for (int j = 0; j < middleList.size(); ++j) {
        Rcpp::List innerList = middleList[j];
        T_shock tmp_shock = {Rcpp::as<std::string>(innerList["var"]),
                             Rcpp::as<Eigen::ArrayXd>(innerList["values"]),
                             Rcpp::as<bool>(innerList["log_shock"])};

        (*this)[tt - 1].push_back(std::move(tmp_shock));
      }
    }
  }
};

// return class for residual-jacobian
class T_resjac {

public:
  Eigen::ArrayXd resid;
  Eigen::ArrayXXd jac;

  T_resjac() = default;

  T_resjac(const Eigen::ArrayXd Resid, const Eigen::ArrayXXd Jac) : resid(Resid), jac(Jac) {}

};

// return class for stochsim_cpp
class T_stochsim {

public:
  Eigen::ArrayXd sd;
  Eigen::ArrayXd autocor;
  Eigen::ArrayXXd cor;
  std::vector<std::string> names;
  int num_sims_excluded = 0;
  int num_check_fails = 0;

  T_stochsim() = default;

  T_stochsim(const Eigen::ArrayXd Sd, const Eigen::ArrayXd Autocor, const Eigen::ArrayXXd Cor, const std::vector<std::string> Names, const int Num_Sims_Excluded, const int Num_Check_Fails) : sd(Sd), autocor(Autocor), cor(Cor), names(Names), num_sims_excluded(Num_Sims_Excluded), num_check_fails(Num_Check_Fails) {}

};

enum Enum_Termin { max_iter, small_resid, non_finite, singular_jac };

// return class for findroot
class T_findroot {

public:
  Eigen::ArrayXd root;
  Eigen::ArrayXd f_root;
  int iter;
  double estim_precis;
  Enum_Termin terminated;

  T_findroot(const Eigen::ArrayXd Root, const Eigen::ArrayXd F_root, int Iter, double Estim, Enum_Termin Termin) : root(Root), f_root(F_root), iter(Iter), estim_precis(Estim), terminated(Termin) {}

};

class T_RunResult {
  
public:  
  Eigen::ArrayXXd res;
  int num_check_fails = 0;

  Rcpp::List convert_to_Rcpp() const;
};

template<typename _T>
constexpr _T if_else(const bool cond, const _T& iftrue, const _T& iffalse); // for the moment outside of Rmod namespace

namespace Rmod {

// overloaded which()
Eigen::ArrayXi which(const Eigen::ArrayXi& v1, const Eigen::ArrayXi& v2);

Eigen::ArrayXi which(const Eigen::ArrayXi& v1, const int x);

Eigen::ArrayXi which(const Eigen::ArrayXb& v);

Eigen::ArrayXb Rin(const std::vector<std::string>& x1, const std::vector<std::string>& x2);

std::string str_collapse(const std::vector<std::string>& strvec, const std::string& collapse = ", ");

Eigen::ArrayXb rep(const Eigen::ArrayXb& x, const int n);

int getdigit(const int i);

void print_iter(const int iter, const int stepsize, const double error, const Eigen::ArrayXd& Res,
                const Eigen::VectorXd& xx, const int neq, const bool dyn, const bool full, const int width);

Eigen::ArrayXd hpfilter(const Eigen::ArrayXd& y, const double lambda = 1600);

Eigen::ArrayXd hpfilter0(const Eigen::ArrayXd& y, const double lambda = 1600);

double var(const Eigen::ArrayXd& x);

double autocor(const Eigen::ArrayXd& x);

Eigen::ArrayXXd cor(const Eigen::ArrayXXd& X);

std::vector<std::string> cvec(const std::vector<std::string>& a, const std::vector<std::string>& b);

std::vector<T_runshock> createshocks(const T_varlist& varlist, const int runs);

void shock_imp(T_shocklist& shocklist, const std::string& var, const double rho, const double shock,
               const bool log_shock = false, const int starttime = 1, const int duration = 200);

void shock_stoch(T_shocklist& shocklist, const std::string& var, const double rho, const Eigen::ArrayXd& shock,
                 const bool log_shock, const int starttime, const int periods);

}

#endif  // RMOD_SUPPORT_H

# ++++++++++++++++++++++++++++ C++ code snippets +++++++++++++++++++++++++++++ #
# put global C++ code snippets resources used in Rmod here

Cpp_resources = list()

# blocked keywords
Cpp_resources[["keywords"]] = c(

                                # C++ keywords according to cppreference.com
                                "alignas",
                                "alignof",
                                "and",
                                "and_eq",
                                "asm",
                                "atomic_cancel",
                                "atomic_commit",
                                "atomic_noexcept",
                                "auto",
                                "bitand",
                                "bitor",
                                "bool",
                                "break",
                                "case",
                                "catch",
                                "char",
                                "char8_t",
                                "char16_t",
                                "char32_t",
                                "class",
                                "compl",
                                "concept",
                                "const",
                                "consteval",
                                "constexpr",
                                "constinit",
                                "const_cast",
                                "continue",
                                "co_await",
                                "co_return",
                                "co_yield",
                                "decltype",
                                "default",
                                "delete",
                                "do",
                                "double",
                                "dynamic_cast",
                                "else",
                                "enum",
                                "explicit",
                                "export",
                                "extern",
                                "false",
                                "float",
                                "for",
                                "friend",
                                "goto",
                                "if",
                                "inline",
                                "int",
                                "long",
                                "mutable",
                                "namespace",
                                "new",
                                "noexcept",
                                "not",
                                "not_eq",
                                "nullptr",
                                "operator",
                                "or",
                                "or_eq",
                                "private",
                                "protected",
                                "public",
                                "reflexpr",
                                "register",
                                "reinterpret_cast",
                                "requires",
                                "return",
                                "short",
                                "signed",
                                "sizeof",
                                "static",
                                "static_assert",
                                "static_cast",
                                "struct",
                                "switch",
                                "synchronized",
                                "template",
                                "this",
                                "thread_local",
                                "throw",
                                "true",
                                "try",
                                "typedef",
                                "typeid",
                                "typename",
                                "union",
                                "unsigned",
                                "using",
                                "virtual",
                                "void",
                                "volatile",
                                "wchar_t",
                                "while",
                                "xor",
                                "xor_eq",

                                # C-compatibility names potentially in global scope (cstdlib)
                                "abort",
                                "abs",
                                "atexit",
                                "atof",
                                "atoi",
                                "atol",
                                "bsearch",
                                "calloc",
                                "div",
                                "exit",
                                "free",
                                "getenv",
                                "labs",
                                "ldiv",
                                "malloc",
                                "qsort",
                                "rand",
                                "realloc",
                                "srand",
                                "system",
                                "printf",
                                "fprintf",
                                "sprintf",
                                "snprintf",
                                "scanf",
                                "fopen",
                                "fclose",
                                "fread",
                                "fwrite",
                                "fseek",
                                "ftell",
                                "putchar",
                                "puts",
                                "getchar",
                                "sin",
                                "cos",
                                "tan",
                                "exp",
                                "log",
                                "sqrt",
                                "pow",
                                "fabs",
                                "ceil",
                                "floor",
                                "fmod",
                                "strlen",
                                "strcmp",
                                "strncmp",
                                "strcpy",
                                "strncpy",
                                "memcpy",
                                "memmove",
                                "memset",
                                "strcat",
                                "strchr",
                                "strrchr",
                                "time",
                                "clock",
                                "localtime",
                                "gmtime",
                                "assert",
                                "setjmp",
                                "longjmp",
                                "signal",
                                "raise",
                                "isalpha",
                                "isdigit",
                                "isspace",
                                "tolower",
                                "toupper",

                                # additional macros
                                "NULL",
                                "INFINITY",
                                "NAN",
                                "EXIT_SUCCESS",
                                "EXIT_FAILURE",
                                "RAND_MAX",
                                "MB_CUR_MAX",

                                # additional function names
                                "min",
                                "max",
                                "index",
                                "rindex",
                                "errno",
                                "main",

                                # additional Rmod-C++-specific names
                                "InData",
                                "Rmoddata",
                                "T_resjac",
                                "T_Rmoddata")

# type name
Cpp_resources[["vec"]]        = "Eigen::ArrayXd"
Cpp_resources[["veci"]]       = "Eigen::ArrayXi"
Cpp_resources[["mat"]]        = "Eigen::ArrayXXd"
Cpp_resources[["array"]]      = "Eigen::Tensor<double, RANK>"

# zeros constructor
Cpp_resources[["vec_zeros"]]  = "Eigen::ArrayXd::Zero"
Cpp_resources[["mat_zeros"]]  = "Eigen::ArrayXXd::Zero"

# automatic differentiation
Cpp_resources[["vec_ad"]]     = "Eigen::AutoDiffScalar<Eigen::VectorXd>"
Cpp_resources[["vec_unit"]]   = "Eigen::VectorXd::Unit"

# funcs.cpp head
Cpp_resources[["funcs_cpp_head"]]  =

r"{#include "RcppEigenInclude.h"
// [[Rcpp::depends(RcppEigen)]]

#include "data.h"
#include "support.h"

using _T  = double;

}"

# funcs.cpp head (ad)
Cpp_resources[["funcs_ad_cpp_head"]] =

r"{#include "RcppEigenInclude.h"
// [[Rcpp::depends(RcppEigen)]]

#include <unsupported/Eigen/AutoDiff>

#include <algorithm>
#include <type_traits>

#include "data.h"
#include "support.h"

using _T  = Eigen::AutoDiffScalar<Eigen::VectorXd>;

// type helpers for user functions with automatic differentiation (see cpp_func_head_ad() in R/syntax.R)
// NOTE: Eigen's AutoDiffScalar does not support mixing derivatives of different sizes in expressions (undefined behavior),
//       hence AutoDiffScalars with derivatives of size 0 (constants) must not be created
namespace Rmod {

template <typename T>
struct is_ad : std::false_type {};

template <typename D>
struct is_ad<Eigen::AutoDiffScalar<D>> : std::true_type {};

// _T if any of the types is an AutoDiffScalar, double otherwise
template <typename... Ts>
using ad_t = std::conditional_t<(is_ad<std::decay_t<Ts>>::value || ...), _T, double>;

template <typename T>
inline Eigen::Index ad_size(const T& x) {
  if constexpr (is_ad<T>::value) {
    return x.derivatives().size();
  } else {
    return 0;
  }
}

// evaluates an expression to double or _T (depending on its type)
template <typename E>
inline ad_t<E> ad_eval(const E& e) {
  return e;
}

// converts an expression to R (double or _T), derivatives of size 0 are set to zero vectors of the size of the AD arguments
template <typename R, typename E, typename... Args>
inline R ad_coherent(const E& e, const Args&... args) {
  if constexpr (std::is_same_v<R, double>) {
    static_assert(!is_ad<E>::value, "AutoDiffScalar in a user function without AutoDiffScalar arguments");
    return e;
  } else {
    R out = e;
    if (out.derivatives().size() == 0) {
      Eigen::Index n = 0;
      ((n = std::max(n, ad_size(args))), ...);
      if (n > 0) out.derivatives() = Eigen::VectorXd::Zero(n);
    }
    return out;
  }
}

}  // namespace Rmod

}"

# funcs.h head (static)
Cpp_resources[["funcs_h_head_stat"]]   =

"T_resjac ss_func(const " %+% Cpp_resources[["vec"]] %+% "& _ins, const bool _compJac, const int& _t0, T_Rmoddata& Rmoddata);"

# funcs.h head (dynamic)
Cpp_resources[["funcs_h_head_dyn"]]   =

"T_resjac dyn_func(const " %+% Cpp_resources[["vec"]] %+% "& _ins, const bool _compJac, const int _t0, T_Rmoddata& Rmoddata);"

# dyn_func
Cpp_resources[["dyn_func"]]       =

"T_resjac dyn_func(const " %+% Cpp_resources[["vec"]] %+% "& _ins, const bool _compJac, const int _t0, T_Rmoddata& Rmoddata) {

\t#include \"unpack.h\"
\tconst int tt = _t0 - 1;"

# ss_func
Cpp_resources[["ss_func"]]        =

"T_resjac ss_func(const " %+% Cpp_resources[["vec"]] %+% "& _ins, const bool _compJac, const int& _t0, T_Rmoddata& Rmoddata) {

\t#include \"unpack.h\"
\tconst int tt = _t0 - 1;"

# on-the-fly-tail dynamic
Cpp_resources[["on_the_fly_tail_dynamic"]] =

r"{#include "interface_static.h"
#include "funcs.h"
}"

# on-the-fly-tail static
Cpp_resources[["on_the_fly_tail_static"]] =

r"{#include "funcs.h"
}"

# data.cpp
Cpp_resources[["data_cpp"]] = readLines("inst/resources/data.cpp")

# data_pimpl.cpp
Cpp_resources[["data_pimpl_cpp"]] = readLines("inst/resources/data_pimpl.cpp")

# data.h
Cpp_resources[["data_h"]] = readLines("inst/resources/data.h")

# data_pimpl.h
Cpp_resources[["data_pimpl_h"]] = readLines("inst/resources/data_pimpl.h")

# support.h
Cpp_resources[["support_h"]] = readLines("inst/resources/support.h")

# support.cpp
Cpp_resources[["support_cpp"]] = readLines("inst/resources/support.cpp")

# distributions.h
Cpp_resources[["distributions_h"]] = readLines("inst/resources/distributions.h")

# integrate.h
Cpp_resources[["integrate_h"]] = readLines("inst/resources/integrate.h")

# Rcpp attribute for Boost.Math (BH package) used in distributions.h and integrate.h
Cpp_resources[["depends_bh"]] = "// [[Rcpp::depends(BH)]]"

# static.h
Cpp_resources[["static_h"]] = readLines("inst/resources/static.h")

# static.cpp
Cpp_resources[["static_cpp"]] = readLines("inst/resources/static.cpp")

# dynamic.h
Cpp_resources[["dynamic_h"]] = readLines("inst/resources/dynamic.h")

# dynamic.cpp
Cpp_resources[["dynamic_cpp"]] = readLines("inst/resources/dynamic.cpp")

# interface_static.h
Cpp_resources[["interface_static_h"]] = readLines("inst/resources/interface_static.h")

# interface_static.cpp
Cpp_resources[["interface_static_cpp"]] = readLines("inst/resources/interface_static.cpp")

# interface_dynamic.h
Cpp_resources[["interface_dynamic_h"]] = readLines("inst/resources/interface_dynamic.h")

# interface_dynamic.cpp
Cpp_resources[["interface_dynamic_cpp"]] = readLines("inst/resources/interface_dynamic.cpp")

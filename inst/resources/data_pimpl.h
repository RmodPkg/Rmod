#ifndef RMOD_DATA_H
#define RMOD_DATA_H

#include <memory>

// data class holding all model variables
class T_Rmoddata {

public:

  T_Rmoddata();
  ~T_Rmoddata();
  T_Rmoddata(const Rcpp::List&);
  T_Rmoddata(const T_Rmoddata&);
  T_Rmoddata& operator=(const T_Rmoddata&) = delete;

  void* operator[](const std::string_view name);
  const void* operator[](const std::string_view name) const;
  std::vector<int> getdims(const std::string_view name) const;
  bool is_timedep(const std::string_view name) const;
  int pelems(const std::string_view name) const;

  void toRcppList(Rcpp::List& InData);

private:
  class Impl;
  std::unique_ptr<Impl> pImpl;

};

#endif  // RMOD_DATA_H

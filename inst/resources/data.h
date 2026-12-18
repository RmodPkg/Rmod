#ifndef RMOD_DATA_H
#define RMOD_DATA_H

// data class holding all model variables
class T_Rmoddata {

private:
  std::unordered_map<std::string_view, void*> var_map;
  const std::unordered_map<std::string_view, std::pair<std::vector<int>, bool>> dim_map;

public:
  struct uservars {
    // [[Rmod::var_init]]
  } vars;

  T_Rmoddata(const Rcpp::List&);
  T_Rmoddata(const T_Rmoddata&);
  T_Rmoddata& operator=(const T_Rmoddata&) = delete;

  void* operator[](const std::string_view name);
  const void* operator[](const std::string_view name) const;
  std::vector<int> getdims(const std::string_view name) const;
  bool is_timedep(const std::string_view name) const;
  int pelems(const std::string_view name) const;
  void toRcppList(Rcpp::List& InData);

};

#endif  // RMOD_DATA_H

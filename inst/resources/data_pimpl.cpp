#include "RcppEigenInclude.h"
// [[Rcpp::depends(RcppEigen)]]

#include "data.h"

namespace {
template <typename TensorType>
Rcpp::NumericVector fromTensor(const TensorType& tensor, const Rcpp::RObject& ref) {

  Rcpp::NumericVector out(tensor.size());

  std::copy(tensor.data(), tensor.data() + tensor.size(), out.begin());

  std::vector<std::string> attrNames = ref.attributeNames();
  for (size_t i = 0; i < attrNames.size(); ++i) {
    const std::string nm = attrNames[i];
    out.attr(nm) = ref.attr(nm);
  }
  return out;
}

template<int Rank>
Eigen::Tensor<double, Rank> toTensor(const Rcpp::NumericVector& vec) {

  Rcpp::IntegerVector Rdims;

  if (!vec.hasAttribute("dim")) {
    Rdims = Rcpp::IntegerVector::create(vec.size());
  } else {
    Rdims = vec.attr("dim");
  }

  if(Rdims.size() != Rank) throw std::runtime_error("Rank mismatch.");

  Eigen::array<Eigen::Index, Rank> dims;
  for (int i = 0; i < Rank; ++i) dims[i] = Rdims[i];

  Eigen::TensorMap<Eigen::Tensor<double, Rank>> tensorMap(REAL(vec), dims);
  Eigen::Tensor<double, Rank> tensor;

  if constexpr(Rank == 1) tensor.resize(dims[0]);
  // [[Rmod::tensor_resize]]
  else throw std::runtime_error("Unsupported rank!");

  tensor = tensorMap;
  return tensor;
}

const std::unordered_map<std::string_view, std::pair<std::vector<int>, bool>>& hardcoded_dims() {
  static const std::unordered_map<std::string_view, std::pair<std::vector<int>, bool>> m = {

    // [[Rmod::hardcoded_dims]]

  };
  return m;
}
}

// Implementation
class T_Rmoddata::Impl {

  public:
  std::unordered_map<std::string_view, void*> var_map;
  const std::unordered_map<std::string_view, std::pair<std::vector<int>, bool>> dim_map;

  struct uservars {
    // [[Rmod::var_init]]
  } vars;

  Impl() : dim_map(hardcoded_dims())
  {

    // [[Rmod::map_assign]]

    // [[Rmod::map_buffer_assign]]

  }

  Impl(const Impl& copyfrom)
    : dim_map(hardcoded_dims()),
      vars(copyfrom.vars)
  {

    // [[Rmod::map_assign]]

    // [[Rmod::map_buffer_assign]]

  }

};

// data class constructor
T_Rmoddata::T_Rmoddata(const Rcpp::List& InData)
  : pImpl(std::make_unique<Impl>())
{

  int _tend = Rcpp::as<int>(InData["tend"]); // throws an error if not present in InData

  // dimension check
  auto vec_to_string = [](const std::vector<int>& v) {
    std::ostringstream oss;
    oss << "[";
    for (size_t i = 0; i < v.size(); ++i) {
      oss << v[i];
      if (i + 1 < v.size()) oss << ", ";
    }
    oss << "]";
    return oss.str();
  };

  // dimension check
  for (auto& [name, obj] : pImpl->dim_map) {

    Rcpp::NumericVector v = InData[std::string(name)];

    std::vector<int> Rdims;

    if (!v.hasAttribute("dim")) {
      Rdims.push_back(v.size());
    } else {
      Rdims = Rcpp::as<std::vector<int>>(v.attr("dim"));
    }

    auto dims   = obj.first;
    const bool timedep = obj.second;
    if (timedep) dims.push_back(_tend);

    if (dims != Rdims) {
      throw std::runtime_error("Invalid dimensions for '" + std::string(name) + "': expected: " + vec_to_string(dims) + " passed: " + vec_to_string(Rdims));
    }
  }

  // [[Rmod::var_assign_pImpl]]

  // [[Rmod::map_buffer_assign_pImpl]]

}

T_Rmoddata::T_Rmoddata() : pImpl(std::make_unique<Impl>()) {}

T_Rmoddata::T_Rmoddata(const T_Rmoddata& other) : pImpl(std::make_unique<Impl>(*other.pImpl)) {}

T_Rmoddata::~T_Rmoddata() = default;

void* T_Rmoddata::operator[](const std::string_view name) {
  auto it = pImpl->var_map.find(name);
  if (it != pImpl->var_map.end()) {
    return it->second;
  } else {
    throw std::out_of_range("T_Rmoddata accessor: Variable name not found: " + std::string(name));
  }
}

const void* T_Rmoddata::operator[](const std::string_view name) const {
  auto it = pImpl->var_map.find(name);
  if (it != pImpl->var_map.end()) {
    return it->second;
  } else {
    throw std::out_of_range("T_Rmoddata accessor: Variable name not found: " + std::string(name));
  }
}

std::vector<int> T_Rmoddata::getdims(const std::string_view name) const {
  auto it = pImpl->dim_map.find(name);
  if (it != pImpl->dim_map.end()) {
    return it->second.first;
  } else {
    throw std::out_of_range("T_Rmoddata getdims: Variable name not found: " + std::string(name));
  }
}

bool T_Rmoddata::is_timedep(const std::string_view name) const {
  auto it = pImpl->dim_map.find(name);
  if (it != pImpl->dim_map.end()) {
    return it->second.second;
  } else {
    throw std::out_of_range("T_Rmoddata is_timedep: Variable name not found: " + std::string(name));
  }
}

int T_Rmoddata::pelems(const std::string_view name) const {
  auto dims = getdims(name);
  if (dims.empty()) return 0;

  return std::accumulate(
    dims.begin(), dims.end(),
    1, std::multiplies<int>()
  );
}

void T_Rmoddata::toRcppList(Rcpp::List& InData) {

  // [[Rmod::toRcppList_pImpl]]

}

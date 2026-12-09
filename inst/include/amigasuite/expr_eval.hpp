#pragma once

#include <cstdint>
#include <cctype>
#include <string>
#include <vector>
#include <functional>
#include <stdexcept>
#include <algorithm>
#include <numeric>

namespace amigasuite {

class ExprEvaluator {
public:
  using PathResolver = std::function<std::vector<int64_t>(const std::string&)>;
  
  ExprEvaluator(const std::string& expr, PathResolver resolver)
    : src_(expr), pos_(0), resolver_(std::move(resolver)) {}
  
  std::vector<int64_t> eval() {
    auto res = parse_add_sub();
    skip_ws();
    if (pos_ != src_.size()) {
      throw std::invalid_argument("Unexpected token in expression: '" + src_.substr(pos_) + "'");
    }
    return res;
  }
  
private:
  std::string src_;
  size_t pos_;
  PathResolver resolver_;
  
  void skip_ws() {
    while (pos_ < src_.size() && std::isspace(static_cast<unsigned char>(src_[pos_]))) {
      ++pos_;
    }
  }
  
  bool match(char c) {
    skip_ws();
    if (pos_ < src_.size() && src_[pos_] == c) {
      ++pos_;
      return true;
    }
    return false;
  }
  
  // Grammar: add_sub := mul_div ( ('+' | '-') mul_div )*
  std::vector<int64_t> parse_add_sub() {
    auto lhs = parse_mul_div();
    while (true) {
      if (match('+')) {
        lhs = apply_binop(lhs, parse_mul_div(), [](int64_t a, int64_t b) { return a + b; });
      } else if (match('-')) {
        lhs = apply_binop(lhs, parse_mul_div(), [](int64_t a, int64_t b) { return a - b; });
      } else {
        break;
      }
    }
    return lhs;
  }
  
  // Grammar: mul_div := primary ( ('*' | '/') primary )*
  std::vector<int64_t> parse_mul_div() {
    auto lhs = parse_primary();
    while (true) {
      if (match('*')) {
        lhs = apply_binop(lhs, parse_primary(), [](int64_t a, int64_t b) { return a * b; });
      } else if (match('/')) {
        lhs = apply_binop(lhs, parse_primary(), [](int64_t a, int64_t b) {
          if (b == 0) throw std::runtime_error("Division by zero in expression");
          return a / b;
        });
      } else {
        break;
      }
    }
    return lhs;
  }
  
  // Grammar: primary := '(' add_sub ')' | number | func '(' add_sub ')' | path
  std::vector<int64_t> parse_primary() {
    skip_ws();
    if (match('(')) { 
      auto val = parse_add_sub();
      if (!match(')')) throw std::invalid_argument("Missing closing ')' in expression");
      return val;
    }
    
    if (pos_ < src_.size() && (std::isdigit(static_cast<unsigned char>(src_[pos_])) || src_[pos_] == '-')) {
      size_t start = pos_;
      if (src_[pos_] == '-') ++pos_;
      while (pos_ < src_.size() && std::isdigit(static_cast<unsigned char>(src_[pos_]))) ++pos_;
      int64_t num = std::stoll(src_.substr(start, pos_ - start));
      return {num};
    }
    
    // Identifier: either a function call `fn(...)` or a field path `root$...`
    size_t start = pos_;
    while (pos_ < src_.size() &&
           (std::isalnum(static_cast<unsigned char>(src_[pos_])) ||
           src_[pos_] == '_' || src_[pos_] == '$' ||
           src_[pos_] == '[' || src_[pos_] == ']')) {
      ++pos_;
    }
    if (pos_ == start) {
      throw std::invalid_argument("Expected expression token at: '" + src_.substr(pos_) + "'");
    }
    std::string ident = src_.substr(start, pos_ - start);
    
    if (match('(')) {
      auto arg1 = parse_add_sub();
      if (match(',')) {
        auto arg2 = parse_add_sub();
        if (!match(')')) throw std::invalid_argument("Missing ')' after function '" + ident + "'");
        return apply_func2(ident, arg1, arg2);
      }
      if (!match(')')) throw std::invalid_argument("Missing ')' after function '" + ident + "'");
      return apply_func(ident, arg1);
    }    
    return resolver_(ident);
  }
  
  static std::vector<int64_t> apply_func(const std::string& fn, const std::vector<int64_t>& v) {
    if (fn == "max") {
      if (v.empty()) return {0};
      return {*std::max_element(v.begin(), v.end())};
    }
    if (fn == "min") {
      if (v.empty()) return {0};
      return {*std::min_element(v.begin(), v.end())};
    }
    if (fn == "sum") {
      return {std::accumulate(v.begin(), v.end(), int64_t{0})};
    }
    if (fn == "length") {
      return {static_cast<int64_t>(v.size())};
    }
    throw std::invalid_argument("Unknown function in expression: " + fn);
  }
  
  static std::vector<int64_t> apply_func2(const std::string& fn,
                                          const std::vector<int64_t>& v1,
                                          const std::vector<int64_t>& v2) {
    if (fn == "head") {
      if (v2.size() != 1 || v2[0] < 0) {
        throw std::invalid_argument("head() length must be a non-negative scalar");
      }
      size_t n = std::min(v1.size(), static_cast<size_t>(v2[0]));
      return std::vector<int64_t>(v1.begin(), v1.begin() + n);
    }
    throw std::invalid_argument("Unknown 2-argument function in expression: " + fn);
  }
  
  template <typename Op>
  static std::vector<int64_t> apply_binop(const std::vector<int64_t>& a,
                                          const std::vector<int64_t>& b,
                                          Op op) {
    if (a.size() == 1 && b.size() == 1) return {op(a[0], b[0])};
    if (a.size() == 1) {
      std::vector<int64_t> out(b.size());
      for (size_t i = 0; i < b.size(); ++i) out[i] = op(a[0], b[i]);
      return out;
    }
    if (b.size() == 1) {
      std::vector<int64_t> out(a.size());
      for (size_t i = 0; i < a.size(); ++i) out[i] = op(a[i], b[0]);
      return out;
    }
    if (a.size() != b.size()) {
      throw std::invalid_argument("Vector length mismatch in expression");
    }
    std::vector<int64_t> out(a.size());
    for (size_t i = 0; i < a.size(); ++i) out[i] = op(a[i], b[i]);
    return out;
  }
};

} // namespace amigasuite

#pragma once

#include <cstdint>
#include <cstddef>
#include <cstring>
#include <string>
#include <vector>
#include <stdexcept>
#include <algorithm>

#include "amigasuite/expr_eval.hpp"

namespace amigasuite {

// Read-only view over an untouched raw vector (never mutates underlying bytes)
struct ByteView {
  const uint8_t* data;
  size_t size;
  
  uint8_t read_u8(size_t offset) const {
    if (offset + 1 > size) throw std::out_of_range("Unexpected EOF reading u8");
    return data[offset];
  }
  
  uint16_t read_u16_be(size_t offset) const {
    if (offset + 2 > size) throw std::out_of_range("Unexpected EOF reading u16_be");
    return (static_cast<uint16_t>(data[offset]) << 8) |
      static_cast<uint16_t>(data[offset + 1]);
  }
  
  uint32_t read_u32_be(size_t offset) const {
    if (offset + 4 > size) throw std::out_of_range("Unexpected EOF reading u32_be");
    return (static_cast<uint32_t>(data[offset])     << 24) |
      (static_cast<uint32_t>(data[offset + 1]) << 16) |
      (static_cast<uint32_t>(data[offset + 2]) << 8)  |
      static_cast<uint32_t>(data[offset + 3]);
  }
  
  std::string read_ascii(size_t offset, size_t len) const {
    if (offset + len > size) throw std::out_of_range("Unexpected EOF reading ascii");
    return std::string(reinterpret_cast<const char*>(data + offset), len);
  }
};

// One row from your format definition CSV (.format_lib)
struct FormatRule {
  std::string file_type;
  std::string chunk_type;
  std::string field_name;
  std::string byte_length;
  std::string repeat_count;
  size_t      pad_align;
  std::string condition;     // optional: skip rule if evaluates to 0
  std::string seek_offset;   // optional: move cursor_ to resolved offset before reading
  std::string struct_type;
  std::string var_interpreter;
};

// One concrete entry in the output chunk_map attribute
struct MappedChunk {
  int         node_id;
  int         parent_id;     // 0 = NA (root)
  int         index;         // 1-based element index if inside a struct_list, else 1
  std::string path;
  std::string chunk_type;
  std::string field_name;
  size_t      offset;        // 0-based byte offset into raw vector
  size_t      byte_length;   // total bytes occupied (excluding pad_bytes)
  size_t      pad_bytes;     // 0 or 1 alignment padding bytes
  std::string var_interpreter;
};

class FileMapper {
public:
  FileMapper(ByteView view, const std::vector<FormatRule>& rules)
    : view_(view), rules_(rules) {}
  
  std::vector<MappedChunk> map(const std::string& file_type) {
    map_.clear();
    cursor_ = 0;
    
    // Node 1: root container spanning the file
    map_.push_back({1, 0, 1, "root", "file_body", "root", 0, 0, 0, "struct"});
    map_struct(file_type, "file_body", 1, "root", 0);
    map_[0].byte_length = cursor_;
    
    return map_;
  }
  
private:
  ByteView view_;
  const std::vector<FormatRule>& rules_;
  std::vector<MappedChunk> map_;
  size_t cursor_ = 0;
  
  void map_struct(const std::string& file_type,
                  const std::string& chunk_type,
                  int parent_id,
                  const std::string& parent_path,
                  size_t inherited_size) {
    for (const auto& rule : rules_) {
      bool matches_type = (rule.file_type == file_type) ||
        (rule.file_type == "common" && chunk_type != "file_body");
      if (!matches_type || rule.chunk_type != chunk_type) continue;
      
      // 1. Evaluate optional condition (skip field/struct if 0)
      // 1. Evaluate optional condition (skip field/struct if 0)
      if (!rule.condition.empty()) {
        auto cond_vals = eval_expr(rule.condition, parent_id, inherited_size);
        if (cond_vals.empty() || cond_vals[0] == 0) continue;
      }
      
      // 2. Evaluate optional seek_offset (jump cursor_ to pointer target)
      if (!rule.seek_offset.empty()) {
        auto off_vals = eval_expr(rule.seek_offset, parent_id, inherited_size);
        if (off_vals.size() != 1 || off_vals[0] < 0) {
          throw std::invalid_argument("Invalid seek_offset in rule '" + rule.field_name + "'");
        }
        cursor_ = static_cast<size_t>(off_vals[0]);
      }
      
      if (!rule.struct_type.empty()) {
        std::string target_struct = resolve_struct_type(rule.struct_type, file_type, parent_id);
        
        if (rule.repeat_count == "expr:until_bytes") {
          // Byte-budget loop (e.g., IFF Chunks repeating until ChunkSize - 4 bytes consumed)
          size_t budget = resolve_byte_length(rule.byte_length, 1, inherited_size, parent_id);
          size_t budget_start = cursor_;
          int idx = 0;
          
          while (cursor_ - budget_start < budget) {
            if (cursor_ >= view_.size) {
              throw std::out_of_range("Unexpected EOF while reading '" + rule.field_name + "'");
            }
            ++idx;
            int node_id = static_cast<int>(map_.size() + 1);
            size_t start_offset = cursor_;
            std::string elem_path = parent_path + "/" + rule.field_name +
              "[" + std::to_string(idx) + "]";
            
            map_.push_back({
              node_id, parent_id, idx, elem_path,
              target_struct, rule.field_name,
              start_offset, 0, 0, "struct"
            });
            
            map_struct(file_type, target_struct, node_id, elem_path, 0);
            
            size_t raw_len = cursor_ - start_offset;
            size_t pad = compute_pad(raw_len, rule.pad_align);
            cursor_ += pad;
            
            map_[node_id - 1].byte_length = raw_len;
            map_[node_id - 1].pad_bytes = pad;
          }
          
          size_t consumed = cursor_ - budget_start;
          if (consumed != budget && !(consumed == budget + 1 && cursor_ <= view_.size)) {
            throw std::runtime_error(
                "Chunk container '" + rule.field_name + "' overran declared byte budget (" +
                  std::to_string(consumed) + " vs " + std::to_string(budget) + ")"
            );
          }
        } else if (rule.repeat_count == "expr:until_zero") {
          int idx = 0;
          while (cursor_ < view_.size && view_.read_u8(cursor_) != 0) {
            ++idx;
            int node_id = static_cast<int>(map_.size() + 1);
            size_t start_offset = cursor_;
            std::string elem_path = parent_path + "/" + rule.field_name + "[" + std::to_string(idx) + "]";
            map_.push_back({node_id, parent_id, idx, elem_path, target_struct, rule.field_name, start_offset, 0, 0, "struct"});
            map_struct(file_type, target_struct, node_id, elem_path, 0);
            map_[node_id - 1].byte_length = cursor_ - start_offset;
          }
        } else {
          // Count-based or vectorized-size struct / struct_list
          std::vector<size_t> elem_sizes = resolve_struct_sizes(rule, inherited_size, parent_id);
          bool is_list = (elem_sizes.size() > 1) || (rule.var_interpreter == "struct_list");
          
          for (size_t i = 0; i < elem_sizes.size(); ++i) {
            int idx = static_cast<int>(i + 1);
            int node_id = static_cast<int>(map_.size() + 1);
            size_t start_offset = cursor_;
            std::string elem_path = is_list
            ? (parent_path + "/" + rule.field_name + "[" + std::to_string(idx) + "]")
              : (parent_path + "/" + rule.field_name);
            
            map_.push_back({
              node_id, parent_id, idx, elem_path,
              target_struct, rule.field_name,
              start_offset, 0, 0, "struct"
            });
            
            map_struct(file_type, target_struct, node_id, elem_path, elem_sizes[i]);
            
            size_t raw_len = cursor_ - start_offset;
            size_t pad = compute_pad(raw_len, rule.pad_align);
            cursor_ += pad;
            
            map_[node_id - 1].byte_length = raw_len;
            map_[node_id - 1].pad_bytes = pad;
          }
        }
      } else {
        // Leaf field
        size_t count = resolve_count(rule.repeat_count, parent_id, inherited_size);
        size_t unit_len = resolve_byte_length(rule.byte_length, count, inherited_size, parent_id);
        size_t total_len = unit_len * count;
        size_t pad = compute_pad(total_len, rule.pad_align);
        
        if (cursor_ + total_len + pad > view_.size) {
          throw std::out_of_range("Field '" + rule.field_name + "' exceeds file size");
        }
        
        int node_id = static_cast<int>(map_.size() + 1);
        map_.push_back({
          node_id, parent_id, 1,
          parent_path + "/" + rule.field_name,
          rule.chunk_type, rule.field_name,
          cursor_, total_len, pad, rule.var_interpreter
        });
        
        cursor_ += total_len + pad;
      }
    }
  }
  
  size_t compute_pad(size_t len, size_t align) const {
    if (align <= 1) return 0;
    size_t rem = len % align;
    size_t pad = (rem == 0) ? 0 : (align - rem);
    if (cursor_ == view_.size && pad > 0) return 0;
    return pad;
  }
  
  bool has_chunk_type(const std::string& file_type, const std::string& chunk_type) const {
    for (const auto& r : rules_) {
      bool matches_type = (r.file_type == file_type) ||
        (r.file_type == "common" && chunk_type != "file_body");
      if (matches_type && r.chunk_type == chunk_type) return true;
    }
    return false;
  }
  
  // Resolves static struct_type or dynamic "expr:dispatch_iff(FieldName)"
  std::string resolve_struct_type(const std::string& struct_expr,
                                  const std::string& file_type,
                                  int parent_id) const {
    const std::string prefix = "expr:dispatch_iff(";
    if (struct_expr.rfind(prefix, 0) == 0 && struct_expr.back() == ')') {
      std::string tag_field = struct_expr.substr(prefix.size(), struct_expr.size() - prefix.size() - 1);
      // Look up sibling tag_field under active parent_id
      for (const auto& m : map_) {
        if (m.parent_id == parent_id && m.field_name == tag_field) {
          std::string tag = view_.read_ascii(m.offset, m.byte_length);
          if (has_chunk_type(file_type, tag)) return tag;
          return "iff_unknown_chunk";
        }
      }
      throw std::runtime_error("Tag field '" + tag_field + "' not found for dispatch_iff");
    }
    return struct_expr;
  }
  
  // Helper to extract integer values from a single MappedChunk
  void append_chunk_ints(const MappedChunk& m, std::vector<int64_t>& out) const {
    if (m.var_interpreter == "uint8") {
      for (size_t off = 0; off < m.byte_length; off += 1)
        out.push_back(view_.read_u8(m.offset + off));
    } else if (m.var_interpreter == "uint16") {
      for (size_t off = 0; off < m.byte_length; off += 2)
        out.push_back(view_.read_u16_be(m.offset + off));
    } else if (m.var_interpreter == "uint32") {
      for (size_t off = 0; off < m.byte_length; off += 4)
        out.push_back(view_.read_u32_be(m.offset + off));
    } else if (m.var_interpreter == "int8") {
      for (size_t off = 0; off < m.byte_length; off += 1)
        out.push_back(static_cast<int8_t>(view_.read_u8(m.offset + off)));
    } else if (m.var_interpreter == "int16") {
      for (size_t off = 0; off < m.byte_length; off += 2)
        out.push_back(static_cast<int16_t>(view_.read_u16_be(m.offset + off)));
    } else if (m.var_interpreter == "int32") {
      for (size_t off = 0; off < m.byte_length; off += 4)
        out.push_back(static_cast<int32_t>(view_.read_u32_be(m.offset + off)));
    }
  }
  // Evaluates path queries with parent_id scoping for unqualified sibling names
  std::vector<int64_t> eval_path_query(const std::string& path_expr, int active_parent_id) const {
    bool is_root_qualified = (path_expr.rfind("root$", 0) == 0);
    size_t last_dollar = path_expr.rfind('$');
    std::string target_field = (last_dollar == std::string::npos)
      ? path_expr
    : path_expr.substr(last_dollar + 1);
    // Optional parent struct filter if "[]" is present (e.g., "SampleInfo[]" -> "SampleInfo")
    std::string parent_filter;
    size_t bracket_pos = path_expr.find("[]");
    if (bracket_pos != std::string::npos) {
      size_t prev_dollar = path_expr.rfind('$', bracket_pos);
      size_t start = (prev_dollar == std::string::npos) ? 0 : prev_dollar + 1;
      parent_filter = path_expr.substr(start, bracket_pos - start);
    } else if (last_dollar != std::string::npos && last_dollar > 0) {
      size_t prev_dollar = path_expr.rfind('$', last_dollar - 1);
      size_t start = (prev_dollar == std::string::npos) ? 0 : prev_dollar + 1;
      std::string candidate = path_expr.substr(start, last_dollar - start);
      if (candidate != "root") parent_filter = candidate;
    }
    std::vector<int64_t> out;
    // 1. If unqualified (no "root$" and no "[]"), check immediate siblings under active_parent_id first
    if (!is_root_qualified && parent_filter.empty() && active_parent_id > 0) {
      for (const auto& m : map_) {
        if (m.parent_id == active_parent_id && m.field_name == target_field) {
          append_chunk_ints(m, out);
        }
      }
      if (!out.empty()) return out;
    }
    // 2. Otherwise search globally (filtered by parent_filter if "[]" was specified)
    for (const auto& m : map_) {
      if (m.field_name != target_field) continue;
      if (!parent_filter.empty() && m.parent_id > 0) {
        if (map_[m.parent_id - 1].field_name != parent_filter) continue;
      }
      append_chunk_ints(m, out);
    }
    return out;
  }
  std::vector<int64_t> eval_expr(const std::string& raw_expr,
                                 int active_parent_id,
                                 size_t inherited_size = 0) const {
    std::string body = (raw_expr.rfind("expr:", 0) == 0) ? raw_expr.substr(5) : raw_expr;
    ExprEvaluator evaluator(body, [this, active_parent_id, inherited_size](const std::string& path) -> std::vector<int64_t> {
      if (path == "inherit") {
        return {static_cast<int64_t>(inherited_size)};
      }
      if (path == "has_tracker_flag") {
        if (view_.size < 1084) return {0};
        std::string sig = view_.read_ascii(1080, 4);
        bool ok = (sig == "M.K." || sig == "M!K!" || sig == "FLT4" || sig == "FLT8" ||
                   sig == "CD81" || sig == "OCTA") ||
                   (sig[1] == 'C' && sig[2] == 'H' && sig[3] == 'N' &&
                   sig[0] >= '1' && sig[0] <= '9') ||
                   (sig[2] == 'C' && sig[3] == 'H' &&
                   sig[0] >= '1' && sig[0] <= '3' && sig[1] >= '0' && sig[1] <= '9');
        return {ok ? 1 : 0};
      }
      if (path == "num_tracker_channels") {
        if (view_.size < 1084) return {4};
        std::string sig = view_.read_ascii(1080, 4);
        if (sig == "FLT8" || sig == "CD81" || sig == "OCTA") return {8};
        if (sig[1] == 'C' && sig[2] == 'H' && sig[3] == 'N' &&
            sig[0] >= '1' && sig[0] <= '9') {
          return {static_cast<int64_t>(sig[0] - '0')};
        }
        if (sig[2] == 'C' && sig[3] == 'H' &&
            sig[0] >= '1' && sig[0] <= '3' && sig[1] >= '0' && sig[1] <= '9') {
          return {static_cast<int64_t>((sig[0] - '0') * 10 + (sig[1] - '0'))};
        }
        return {4};
      }
      return this->eval_path_query(path, active_parent_id);
    });
    return evaluator.eval();
  }
  std::vector<size_t> resolve_struct_sizes(const FormatRule& rule,
                                           size_t inherited_size,
                                           int parent_id) const {
    if (rule.byte_length == "expr:inherit") {
      size_t n = resolve_count(rule.repeat_count, parent_id, inherited_size);
      return std::vector<size_t>(n, inherited_size);
    }
    if (rule.byte_length == "expr:endoffile") {
      size_t n = resolve_count(rule.repeat_count, parent_id, inherited_size);
      size_t rem = (view_.size - cursor_) / (n > 0 ? n : 1);
      return std::vector<size_t>(n, rem);
    }
    if (rule.byte_length.rfind("expr:", 0) == 0) {
      auto vals = eval_expr(rule.byte_length, parent_id, inherited_size);
      std::vector<size_t> sizes;
      sizes.reserve(vals.size());
      for (int64_t v : vals) sizes.push_back(static_cast<size_t>(v));
      return sizes;
    }
    size_t n = resolve_count(rule.repeat_count, parent_id, inherited_size);
    size_t fixed_len = rule.byte_length.empty() ? 0 : static_cast<size_t>(std::stoul(rule.byte_length));
    return std::vector<size_t>(n, fixed_len);
  }
  size_t resolve_count(const std::string& expr, int parent_id, size_t inherited_size = 0) const {
    if (expr.empty()) return 1;
    auto vals = eval_expr(expr, parent_id, inherited_size);
    if (vals.size() != 1 || vals[0] < 0) {
      throw std::invalid_argument("repeat_count must evaluate to a non-negative scalar: " + expr);
    }
    return static_cast<size_t>(vals[0]);
  }
  size_t resolve_byte_length(const std::string& expr,
                             size_t count,
                             size_t inherited_size,
                             int parent_id) const {
    if (expr.empty()) return 0;
    if (expr == "expr:endoffile") {
      return (view_.size - cursor_) / (count > 0 ? count : 1);
    }
    if (expr == "expr:inherit") {
      return inherited_size;
    }
    if (expr == "expr:until_zero") {
      size_t pos = cursor_;
      while (pos < view_.size && view_.read_u8(pos) != 0) {
        ++pos;
      }
      if (pos >= view_.size) {
        throw std::out_of_range("Unexpected EOF while scanning for null terminator");
      }
      return (pos - cursor_) + 1; // includes trailing 0x00 byte
    }
    auto vals = eval_expr(expr, parent_id, inherited_size);
    if (vals.size() != 1) {
      throw std::invalid_argument("Scalar field byte_length must evaluate to 1 value: " + expr);
    }
    return static_cast<size_t>(vals[0]);
  }
};
} // namespace amigasuite
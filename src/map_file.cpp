#include <cpp11.hpp>
#include "amigasuite/mapper.hpp"

using namespace cpp11;

[[cpp11::register]]
cpp11::data_frame cpp_map_file(cpp11::raws raw_vec,
                               std::string file_type,
                               cpp11::data_frame rules_df) {
  amigasuite::ByteView view{
    reinterpret_cast<const uint8_t*>(RAW(raw_vec)),
    static_cast<size_t>(raw_vec.size())
  };
  
  strings f_type  = rules_df["file_type"];
  strings c_type  = rules_df["chunk_type"];
  strings f_name  = rules_df["field_name"];
  strings b_len   = rules_df["byte_length"];
  strings r_cnt   = rules_df["repeat_count"];
  integers align  = rules_df["pad_align"];
  strings cond    = rules_df["condition"];
  strings seek    = rules_df["seek_offset"];
  strings s_type  = rules_df["struct_type"];
  strings interp  = rules_df["var_interpreter"];
  
  std::vector<amigasuite::FormatRule> rules;
  rules.reserve(rules_df.nrow());
  
  for (R_xlen_t i = 0; i < rules_df.nrow(); ++i) {
    rules.push_back({
      std::string(f_type[i]),
      std::string(c_type[i]),
      std::string(f_name[i]),
      std::string(b_len[i]),
      std::string(r_cnt[i]),
      static_cast<size_t>(align[i] == NA_INTEGER ? 1 : align[i]),
      std::string(cond[i]),
      std::string(seek[i]),
      std::string(s_type[i]),
      std::string(interp[i])
    });
  }
  
  amigasuite::FileMapper mapper(view, rules);
  auto mapped = mapper.map(file_type);
  
  size_t n = mapped.size();
  writable::integers node_id(n), parent_id(n), index(n);
  writable::doubles  offset(n), byte_length(n), pad_bytes(n);
  writable::strings  path(n), chunk_type(n), field_name(n), var_interpreter(n);
  
  for (size_t i = 0; i < n; ++i) {
    node_id[i]         = mapped[i].node_id;
    parent_id[i]       = mapped[i].parent_id == 0 ? NA_INTEGER : mapped[i].parent_id;
    index[i]           = mapped[i].index;
    path[i]            = mapped[i].path;
    chunk_type[i]      = mapped[i].chunk_type;
    field_name[i]      = mapped[i].field_name;
    offset[i]          = static_cast<double>(mapped[i].offset);
    byte_length[i]     = static_cast<double>(mapped[i].byte_length);
    pad_bytes[i]       = static_cast<double>(mapped[i].pad_bytes);
    var_interpreter[i] = mapped[i].var_interpreter;
  }
  
  return writable::data_frame({
    "node_id"_nm         = node_id,
      "parent_id"_nm       = parent_id,
      "index"_nm           = index,
      "path"_nm            = path,
      "chunk_type"_nm      = chunk_type,
      "field_name"_nm      = field_name,
      "offset"_nm          = offset,
      "byte_length"_nm     = byte_length,
      "pad_bytes"_nm       = pad_bytes,
      "var_interpreter"_nm = var_interpreter
  });
}

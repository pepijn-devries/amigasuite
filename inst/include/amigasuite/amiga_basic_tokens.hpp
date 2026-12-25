#pragma once

#include <algorithm>
#include <cctype>
#include <cmath>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <stdexcept>
#include <string>
#include <unordered_map>
#include <unordered_set>
#include <vector>

namespace amigasuite {

struct BasicTokenTable {
  // Maps 1-byte (code << 8) or 2-byte ((b1 << 8) | b2) opcode -> keyword text
  std::unordered_map<uint16_t, std::string> by_code;
  // Maps UPPERCASE keyword text -> 1-byte or 2-byte opcode
  std::unordered_map<std::string, uint16_t> by_word;
  // Set of first bytes that begin a 2-byte opcode sequence
  std::unordered_set<uint8_t> two_byte_prefixes;
  
  static std::string to_upper(const std::string& s) {
    std::string out = s;
    for (char& c : out) {
      c = static_cast<char>(std::toupper(static_cast<unsigned char>(c)));
    }
    return out;
  }
  
  static BasicTokenTable from_lookup(const std::vector<uint32_t>& codes,
                                     const std::vector<std::string>& words) {
    if (codes.size() != words.size()) {
      throw std::invalid_argument("lookup_codes and lookup_words must have equal length");
    }
    BasicTokenTable tbl;
    for (size_t i = 0; i < codes.size(); ++i) {
      uint16_t code = static_cast<uint16_t>(codes[i] & 0xFFFFu);
      // Normalize single-byte codes stored as 0xXX00 vs 0x00XX
      if (code <= 0x00FFu && code != 0x0000u) {
        code = static_cast<uint16_t>(code << 8);
      }
      const std::string& word = words[i];
      tbl.by_code[code] = word;
      tbl.by_word[to_upper(word)] = code;
      if ((code & 0x00FFu) != 0u) {
        tbl.two_byte_prefixes.insert(static_cast<uint8_t>(code >> 8));
      }
    }
    return tbl;
  }
};

namespace detail {

inline uint16_t read_u16_be(const uint8_t* p) {
  return static_cast<uint16_t>((static_cast<uint16_t>(p[0]) << 8) |
                               static_cast<uint16_t>(p[1]));
}

inline int16_t read_i16_be(const uint8_t* p) {
  return static_cast<int16_t>(read_u16_be(p));
}

inline uint32_t read_u32_be(const uint8_t* p) {
  return (static_cast<uint32_t>(p[0]) << 24) |
    (static_cast<uint32_t>(p[1]) << 16) |
    (static_cast<uint32_t>(p[2]) << 8) |
    static_cast<uint32_t>(p[3]);
}

inline int32_t read_i32_be(const uint8_t* p) {
  return static_cast<int32_t>(read_u32_be(p));
}

inline uint64_t read_u64_be(const uint8_t* p) {
  return (static_cast<uint64_t>(read_u32_be(p)) << 32) |
    static_cast<uint64_t>(read_u32_be(p + 4));
}

inline void write_u16_be(std::vector<uint8_t>& out, uint16_t v) {
  out.push_back(static_cast<uint8_t>((v >> 8) & 0xFFu));
  out.push_back(static_cast<uint8_t>(v & 0xFFu));
}

inline void write_u32_be(std::vector<uint8_t>& out, uint32_t v) {
  out.push_back(static_cast<uint8_t>((v >> 24) & 0xFFu));
  out.push_back(static_cast<uint8_t>((v >> 16) & 0xFFu));
  out.push_back(static_cast<uint8_t>((v >> 8) & 0xFFu));
  out.push_back(static_cast<uint8_t>(v & 0xFFu));
}

inline void write_u64_be(std::vector<uint8_t>& out, uint64_t v) {
  write_u32_be(out, static_cast<uint32_t>((v >> 32) & 0xFFFFFFFFu));
  write_u32_be(out, static_cast<uint32_t>(v & 0xFFFFFFFFu));
}

inline std::string strip_type_suffix(const std::string& name) {
  if (!name.empty() && std::strchr("$%!#&", name.back()) != nullptr) {
    return name.substr(0, name.size() - 1);
  }
  return name;
}

inline uint16_t intern_basic_symbol(std::vector<std::string>& symbols,
                                    const std::string& name) {
  const std::string target = BasicTokenTable::to_upper(name);
  for (size_t i = 0; i < symbols.size(); ++i) {
    if (BasicTokenTable::to_upper(symbols[i]) == target) {
      return static_cast<uint16_t>(i);
    }
  }
  if (symbols.size() >= 0xFFFFu) {
    throw std::overflow_error("AmigaBASIC symbol table exceeds 65535 entries");
  }
  symbols.push_back(name);
  return static_cast<uint16_t>(symbols.size() - 1);
}

inline std::string format_single_be(uint32_t bits) {
  float f = 0.0f;
  std::memcpy(&f, &bits, sizeof(float));
  char buf[64];
  std::snprintf(buf, sizeof(buf), "%.7g", static_cast<double>(f));
  std::string s(buf);
  for (char& c : s) {
    if (c == 'e') c = 'E';
  }
  if (s.find('.') == std::string::npos && s.find('E') == std::string::npos) {
    s.push_back('!');
  }
  return s;
}

inline std::string format_double_be(uint64_t bits) {
  double d = 0.0;
  std::memcpy(&d, &bits, sizeof(double));
  char buf[64];
  std::snprintf(buf, sizeof(buf), "%.16g", d);
  std::string s(buf);
  bool has_exp = false;
  for (char& c : s) {
    if (c == 'e' || c == 'E') {
      c = 'D';
      has_exp = true;
    }
  }
  if (!has_exp) {
    s.push_back('#');
  }
  return s;
}

inline bool is_ident_start(unsigned char c) {
  return std::isalpha(c) != 0;
}

inline bool is_ident_char(unsigned char c) {
  return std::isalnum(c) != 0 || c == '.';
}

inline bool is_branch_target_keyword(const std::string& upper_kw) {
  return upper_kw == "GOTO" || upper_kw == "GOSUB" || upper_kw == "RESTORE" ||
    upper_kw == "BREAK" || upper_kw == "COLLISION" || upper_kw == "ERROR" ||
    upper_kw == "MENU" || upper_kw == "MOUSE" || upper_kw == "TIMER";
}

inline bool is_label_only_keyword(const std::string& upper_kw) {
  return upper_kw == "GOTO" || upper_kw == "GOSUB" || upper_kw == "RESTORE";
}

}  // namespace detail

// Parse [len][chars...] symbol table entries
// Parse [len][chars...] symbol table entries (skipping optional 1-byte AmigaBASIC 1.2+ header > 40)
inline std::vector<std::string> parse_basic_symbols(const uint8_t* data,
                                                    size_t len) {
  std::vector<std::string> out;
  size_t i = 0;
  if (len > 1 && data[0] > 40) {
    i = 1;
  }
  while (i < len) {
    const uint8_t n = data[i++];
    if (n == 0 || i + n > len) break;
    out.emplace_back(reinterpret_cast<const char*>(data + i), n);
    i += n;
  }
  return out;
}

// Serialize symbol table back to [len][chars...]
inline std::vector<uint8_t> encode_basic_symbols(
    const std::vector<std::string>& symbols) {
  std::vector<uint8_t> out;
  for (size_t k = 0; k < symbols.size(); ++k) {
    const std::string& s = symbols[k];
    const size_t n = s.size() > 255 ? 255 : s.size();
    out.push_back(uint8_t(n));
    for (size_t j = 0; j < n; ++j) {
      out.push_back(uint8_t(s[j]));
    }
  }
  return out;
}

// Decode a single line's `Tokens` byte slice (byte 0 = indent, last 2 bytes = trailer)
inline std::string decode_amiga_basic_tokens(
    const uint8_t* data,
    size_t len,
    const BasicTokenTable& table,
    const std::vector<std::string>& symbols) {
  if (len == 0) return "";
  
  const uint8_t indent = data[0];
  std::string out(indent, ' ');
  const size_t end = (len >= 2) ? (len - 2) : len;
  const bool has_line_num_flag = (len >= 2) && ((data[len - 1] & 0x80u) != 0u);
  size_t i = 1;
  
  // Check for leading numeric line label (big-endian uint16)
  if (indent == 0 && (i + 2) <= end) {
    const uint8_t b0 = data[i];
    const uint16_t code1 = static_cast<uint16_t>(b0) << 8;
    const uint16_t code2 = detail::read_u16_be(data + i);
    const bool is_tok = table.by_code.count(code1) || table.by_code.count(code2) ||
      (b0 >= 0x01 && b0 <= 0x03);
    if (has_line_num_flag || !is_tok) {
      out += std::to_string(code2);
      i += 2;
      if (i < end) out.push_back(' ');
    }
  }
  
  while (i < end) {
    const uint8_t b = data[i];
    
    // Quoted string literal: copy verbatim until closing '"' or end of line
    if (b == 0x22) {
      out.push_back('"');
      ++i;
      while (i < end && data[i] != 0x22) {
        if (data[i] != 0x00) out.push_back(static_cast<char>(data[i]));
        ++i;
      }
      if (i < end && data[i] == 0x22) {
        out.push_back('"');
        ++i;
      }
      continue;
    }
    
    // Two-byte opcode lookup
    if (table.two_byte_prefixes.count(b) && (i + 1) < end) {
      const uint16_t code2 = detail::read_u16_be(data + i);
      auto it2 = table.by_code.find(code2);
      if (it2 != table.by_code.end()) {
        const std::string& kw = it2->second;
        if ((kw == "'" || kw == "REM") && !out.empty() && out.back() == ':') {
          out.pop_back();
        }
        out += kw;
        i += 2;
        if (kw == "'" || kw == "REM") {
          while (i < end) out.push_back(static_cast<char>(data[i++]));
        }
        continue;
      }
    }
    
    // Single-byte opcode lookup
    const uint16_t code1 = static_cast<uint16_t>(b) << 8;
    auto it1 = table.by_code.find(code1);
    if (it1 != table.by_code.end()) {
      const std::string& kw = it1->second;
      if ((kw == "ELSE" || kw == "REM") && !out.empty() && out.back() == ':') {
        out.pop_back();
      }
      out += kw;
      ++i;
      if (kw == "REM") {
        while (i < end) out.push_back(static_cast<char>(data[i++]));
      }
      continue;
    }
    
    // Symbol / label references: 0x01 (var), 0x02 (label def), 0x03 0x00 (label ref)
    if (b == 0x01 || b == 0x02 || b == 0x03) {
      ++i;
      if (b == 0x03 && i < end) ++i;  // skip 0x00 pad byte on label ref
      if (i + 2 <= end) {
        const uint16_t idx = detail::read_u16_be(data + i);
        i += 2;
        if (idx < symbols.size()) {
          out += symbols[idx];
        } else {
          out += "SYM_" + std::to_string(idx);
        }
      }
      continue;
    }
    
    // Redundant 4-byte metadata block sometimes emitted after THEN / ELSEIF
    if (b == 0x08) {
      i = std::min(end, i + 4);
      continue;
    }
    
    // Inline small integer constants 0..9 (0x11..0x1A)
    if (b >= 0x11 && b <= 0x1A) {
      out += std::to_string(static_cast<int>(b - 0x11));
      ++i;
      continue;
    }
    
    // Inline 1-byte unsigned integer (0x0F)
    if (b == 0x0F && i + 1 < end) {
      out += std::to_string(static_cast<unsigned int>(data[i + 1]));
      i += 2;
      continue;
    }
    
    // Inline octal (0x0B) & hex (0x0C) uint16
    if ((b == 0x0B || b == 0x0C) && i + 2 < end) {
      char buf[16];
      const uint16_t v = detail::read_u16_be(data + i + 1);
      if (b == 0x0B) {
        std::snprintf(buf, sizeof(buf), "&O%o", static_cast<unsigned int>(v));
      } else {
        std::snprintf(buf, sizeof(buf), "&H%X", static_cast<unsigned int>(v));
      }
      out += buf;
      i += 3;
      continue;
    }
    // Inline 24-bit unsigned line reference (0x0E 0x00 )
    if (b == 0x0E && i + 3 < end) {
      const uint32_t v = (static_cast<uint32_t>(data[i + 1]) << 16) |
        (static_cast<uint32_t>(data[i + 2]) << 8) |
        static_cast<uint32_t>(data[i + 3]);
      out += std::to_string(v);
      i += 4;
      continue;
    }
    // Inline signed 16-bit integer (0x1C)
    if (b == 0x1C && i + 2 < end) {
      out += std::to_string(detail::read_i16_be(data + i + 1));
      i += 3;
      continue;
    }
    // Inline IEEE-754 single-precision float (0x1D)
    if (b == 0x1D && i + 4 < end) {
      out += detail::format_single_be(detail::read_u32_be(data + i + 1));
      i += 5;
      continue;
    }
    // Inline signed 32-bit long integer (0x1E)
    if (b == 0x1E && i + 4 < end) {
      out += std::to_string(detail::read_i32_be(data + i + 1)) + "&";
      i += 5;
      continue;
    }
    // Inline IEEE-754 double-precision float (0x1F)
    if (b == 0x1F && i + 8 < end) {
      out += detail::format_double_be(detail::read_u64_be(data + i + 1));
      i += 9;
      continue;
    }
    // Raw ASCII punctuation / whitespace
    out.push_back(static_cast<char>(b));
    ++i;
  }
  return out;
}
// Encode a single BASIC source line into Tokens bytes (updates symbols in place)
inline std::vector<uint8_t> encode_amiga_basic_tokens(
    const std::string& line,
    const BasicTokenTable& table,
    std::vector<std::string>& symbols) {
  std::vector<uint8_t> out;
  // 1. Leading indentation byte
  size_t indent = 0;
  while (indent < line.size() && line[indent] == ' ') {
    ++indent;
  }
  if (indent > 255) indent = 255;
  out.push_back(static_cast<uint8_t>(indent));
  size_t i = indent;
  bool at_line_start = (indent == 0);
  uint8_t trailing_marker = 0x00;
  std::string active_branch_kw;
  auto emit_opcode = [&](uint16_t code) {
    out.push_back(static_cast<uint8_t>(code >> 8));
    if ((code & 0x00FFu) != 0u) {
      out.push_back(static_cast<uint8_t>(code & 0x00FFu));
    }
  };
  while (i < line.size()) {
    const unsigned char c = static_cast<unsigned char>(line[i]);
    // Statement separator resets branch keyword context
    if (c == ':') {
      active_branch_kw.clear();
      at_line_start = false;
      out.push_back(':');
      ++i;
      continue;
    }
    // Quoted string literal
    if (c == '"') {
      at_line_start = false;
      out.push_back('"');
      ++i;
      while (i < line.size() && line[i] != '"') {
        out.push_back(static_cast<uint8_t>(line[i++]));
      }
      if (i < line.size() && line[i] == '"') {
        out.push_back('"');
        ++i;
      }
      continue;
    }
    // Shorthand '?' -> PRINT
    if (c == '?') {
      at_line_start = false;
      auto it = table.by_word.find("PRINT");
      if (it != table.by_word.end()) {
        emit_opcode(it->second);
      } else {
        out.push_back('?');
      }
      ++i;
      continue;
    }
    // Single-quote comment: insert ':' if preceded by statement tokens, then copy rest verbatim
    if (c == '\x27') {
      if (out.size() > 1 && out.back() != ':') {
        out.push_back(':');
      }
      auto it = table.by_word.find("'");
      if (it != table.by_word.end()) {
        emit_opcode(it->second);
      } else {
        out.push_back('\x27');
      }
      ++i;
      while (i < line.size()) {
        out.push_back(static_cast<uint8_t>(line[i++]));
      }
      break;
    }
    // Hex (&H...) or Octal (&O...) integer literal
    if (c == '&' && (i + 2) < line.size() &&
        (std::toupper(static_cast<char>(line[i + 1])) == 'H' ||
        std::toupper(static_cast<char>(line[i + 1])) == 'O')) {
      at_line_start = false;
      const bool is_hex = std::toupper(static_cast<char>(line[i + 1])) == 'H';
      const int base = is_hex ? 16 : 8;
      size_t j = i + 2;
      while (j < line.size() &&
             (is_hex ? std::isxdigit(static_cast<char>(line[j]))
                : (line[j] >= '0' && line[j] <= '7'))) {
        ++j;
      }
      if (j > i + 2) {
        const std::string digits = line.substr(i + 2, j - (i + 2));
        const unsigned long val = std::strtoul(digits.c_str(), nullptr, base);
        out.push_back(is_hex ? 0x0C : 0x0B);
        detail::write_u16_be(out, static_cast<uint16_t>(val & 0xFFFFu));
        i = j;
        continue;
      }
    }
    // Numeric literal (or leading line number / branch line reference)
    if (std::isdigit(c) ||
        (c == '.' && (i + 1) < line.size() &&
        std::isdigit(static_cast<char>(line[i + 1])))) {
      size_t j = i;
      bool has_dot = false;
      bool has_exp = false;
      char exp_char = 0;
      while (j < line.size()) {
        const unsigned char ch = static_cast<unsigned char>(line[j]);
        if (std::isdigit(ch)) {
          ++j;
        } else if (ch == '.' && !has_dot && !has_exp) {
          has_dot = true;
          ++j;
        } else if ((ch == 'E' || ch == 'e' || ch == 'D' || ch == 'd') && !has_exp) {
          has_exp = true;
          exp_char = static_cast<unsigned char>(std::toupper(ch));
          ++j;
          if (j < line.size() && (line[j] == '+' || line[j] == '-')) ++j;
        } else {
          break;
        }
      }
      char type_sigil = 0;
      if (j < line.size() && std::strchr("!#%&", line[j]) != nullptr) {
        type_sigil = line[j++];
      }
      std::string num_str = line.substr(i, j - i - (type_sigil ? 1 : 0));
      for (char& ch : num_str) {
        if (ch == 'd' || ch == 'D') ch = 'E';
      }
      // Case A: Leading numeric line label
      if (at_line_start && !has_dot && !has_exp && type_sigil == 0) {
        const unsigned long ln_num = std::strtoul(num_str.c_str(), nullptr, 10);
        detail::write_u16_be(out, static_cast<uint16_t>(ln_num & 0xFFFFu));
        trailing_marker = 0x80;
        at_line_start = false;
        if (j < line.size() && line[j] == ' ') ++j;
        i = j;
        continue;
      }
      // Case B: Numeric line reference after GOTO / GOSUB / RESTORE / ON ... GOTO etc.
      if (!active_branch_kw.empty() && !has_dot && !has_exp && type_sigil == 0) {
        const unsigned long ref_num = std::strtoul(num_str.c_str(), nullptr, 10);
        out.push_back(0x0E);
        out.push_back(0x00);
        detail::write_u16_be(out, static_cast<uint16_t>(ref_num & 0xFFFFu));
        at_line_start = false;
        i = j;
        continue;
      }
      at_line_start = false;
      const double val = std::strtod(num_str.c_str(), nullptr);
      char resolved_type = type_sigil;
      if (resolved_type == 0) {
        if (exp_char == 'D') {
          resolved_type = '#';
        } else if (exp_char == 'E' || has_dot) {
          size_t sig_digits = 0;
          for (char ch : num_str) {
            if (ch == 'E') break;
            if (std::isdigit(static_cast<char>(ch))) ++sig_digits;
          }
          resolved_type = (sig_digits > 7) ? '#' : '!';
        } else {
          resolved_type = (val >= -32767.0 && val <= 32767.0) ? '%' : '&';
        }
      }
      if (resolved_type == '%') {
        const long iv = std::lround(val);
        if (iv >= 0 && iv <= 9) {
          out.push_back(static_cast<uint8_t>(0x11 + iv));
        } else if (iv >= 10 && iv <= 255) {
          out.push_back(0x0F);
          out.push_back(static_cast<uint8_t>(iv));
        } else {
          out.push_back(0x1C);
          detail::write_u16_be(out, static_cast<uint16_t>(static_cast<int16_t>(iv)));
        }
      } else if (resolved_type == '&') {
        const int32_t lv = static_cast<int32_t>(std::llround(val));
        out.push_back(0x1E);
        detail::write_u32_be(out, static_cast<uint32_t>(lv));
      } else if (resolved_type == '#') {
        uint64_t bits = 0;
        std::memcpy(&bits, &val, sizeof(double));
        out.push_back(0x1F);
        detail::write_u64_be(out, bits);
      } else {
        const float fv = static_cast<float>(val);
        uint32_t bits = 0;
        std::memcpy(&bits, &fv, sizeof(float));
        out.push_back(0x1D);
        detail::write_u32_be(out, bits);
      }
      i = j;
      continue;
    }
    // Keyword or identifier/label
    if (detail::is_ident_start(c)) {
      size_t j = i;
      while (j < line.size() && detail::is_ident_char(static_cast<char>(line[j]))) {
        ++j;
      }
      // Check if word + '$' is a built-in string keyword (e.g. INPUT$, CHR$, LEFT$)
      bool matched_dollar_kw = false;
      if (j < line.size() && line[j] == '$') {
        const std::string upper_dollar = BasicTokenTable::to_upper(line.substr(i, j - i + 1));
        auto it_d = table.by_word.find(upper_dollar);
        if (it_d != table.by_word.end()) {
          at_line_start = false;
          emit_opcode(it_d->second);
          i = j + 1;
          matched_dollar_kw = true;
        }
      }
      if (matched_dollar_kw) continue;
      const std::string raw_word = line.substr(i, j - i);
      const std::string upper_word = BasicTokenTable::to_upper(raw_word);
      // Reserved keyword match
      auto it = table.by_word.find(upper_word);
      if (it != table.by_word.end()) {
        at_line_start = false;
        if (upper_word == "REM" && out.size() > 1 && out.back() != ':') {
          out.push_back(':');
        }
        emit_opcode(it->second);
        if (detail::is_branch_target_keyword(upper_word)) {
          active_branch_kw = upper_word;
        }
        i = j;
        if (upper_word == "REM") {
          while (i < line.size()) {
            out.push_back(static_cast<uint8_t>(line[i++]));
          }
          break;
        }
        continue;
      }
      // DEF FN splits 'FN' (0x93) from the function symbol name
      std::string sym_word = raw_word;
      if (upper_word.size() > 2 && upper_word.rfind("FN", 0) == 0) {
        auto it_fn = table.by_word.find("FN");
        if (it_fn != table.by_word.end()) {
          emit_opcode(it_fn->second);
          sym_word = raw_word.substr(2);
        }
      }
      // Attach trailing variable type sigil ($%!#&) if present
      char var_sigil = 0;
      if (j < line.size() && std::strchr("$%!#&", line[j]) != nullptr) {
        var_sigil = line[j++];
      }
      // Determine symbol tag: 0x02 (label def), 0x03 0x00 (label ref), or 0x01 (variable)
      uint8_t tag = 0x01;
      if (at_line_start && j < line.size() && line[j] == ':' && var_sigil == 0) {
        tag = 0x02;
      } else if (detail::is_label_only_keyword(active_branch_kw) && var_sigil == 0) {
        tag = 0x03;
      }
      at_line_start = false;
      const uint16_t sym_idx = detail::intern_basic_symbol(symbols, sym_word);
      out.push_back(tag);
      if (tag == 0x03) out.push_back(0x00);
      detail::write_u16_be(out, sym_idx);
      if (var_sigil != 0) {
        out.push_back(static_cast<uint8_t>(var_sigil));
      }
      i = j;
      continue;
    }
    // Multi-character comparison operators (<=, >=, <>) or single-character operator tokens
    if (i + 1 < line.size()) {
      const std::string two_op = line.substr(i, 2);
      auto it2 = table.by_word.find(two_op);
      if (it2 != table.by_word.end()) {
        at_line_start = false;
        emit_opcode(it2->second);
        i += 2;
        continue;
      }
    }
    const std::string one_op(1, static_cast<char>(c));
    auto it1 = table.by_word.find(one_op);
    if (it1 != table.by_word.end()) {
      at_line_start = false;
      emit_opcode(it1->second);
      ++i;
      continue;
    }
    if (c != ' ') at_line_start = false;
    out.push_back(c);
    ++i;
  }
  // 2. Two-byte end-of-line trailer (0x00 0x00, or 0x00 0x80 for line-numbered lines)
  out.push_back(0x00);
  out.push_back(trailing_marker);
  return out;
}
// Scan encoded token lines, drop unused symbols from symbols, and remap 0x01/0x02/0x03 indices in place
inline bool compact_basic_symbols(std::vector<std::vector<uint8_t>>& encoded_lines,
                                  std::vector<std::string>& symbols,
                                  const BasicTokenTable& table) {
  if (symbols.empty()) return false;
  std::vector<bool> used(symbols.size(), false);
  auto scan_line = [&](std::vector<uint8_t>& line, bool remap,
                       const std::vector<uint16_t>& old_to_new) {
    if (line.size() < 3) return;
    const size_t end = line.size() - 2;
    size_t i = 1;
    // Skip leading line number if present
    if (line[0] == 0 && (i + 2) <= end) {
      const uint8_t b0 = line[i];
      const uint16_t code1 = static_cast<uint16_t>(b0) << 8;
      const uint16_t code2 = detail::read_u16_be(line.data() + i);
      const bool has_flag = (line[line.size() - 1] & 0x80u) != 0u;
      const bool is_tok = table.by_code.count(code1) || table.by_code.count(code2) ||
        (b0 >= 0x01 && b0 <= 0x03);
      if (has_flag || !is_tok) i += 2;
    }
    while (i < end) {
      const uint8_t b = line[i];
      if (b == 0x22) {
        ++i;
        while (i < end && line[i] != 0x22) ++i;
        if (i < end) ++i;
        continue;
      }
      if (table.two_byte_prefixes.count(b) && (i + 1) < end) {
        const uint16_t code2 = detail::read_u16_be(line.data() + i);
        auto it2 = table.by_code.find(code2);
        if (it2 != table.by_code.end()) {
          i += 2;
          if (it2->second == "'" || it2->second == "REM") break;
          continue;
        }
      }
      auto it1 = table.by_code.find(static_cast<uint16_t>(b) << 8);
      if (it1 != table.by_code.end()) {
        ++i;
        if (it1->second == "REM") break;
        continue;
      }
      if (b == 0x01 || b == 0x02 || b == 0x03) {
        ++i;
        if (b == 0x03 && i < end) ++i;
        if (i + 2 <= end) {
          const uint16_t idx = detail::read_u16_be(line.data() + i);
          if (idx < symbols.size()) {
            if (!remap) {
              used[idx] = true;
            } else {
              const uint16_t nidx = old_to_new[idx];
              line[i] = static_cast<uint8_t>(nidx >> 8);
              line[i + 1] = static_cast<uint8_t>(nidx & 0xFFu);
            }
          }
          i += 2;
        }
        continue;
      }
      if (b == 0x08) { i = std::min(end, i + 4); continue; }
      if (b == 0x0F) { i += 2; continue; }
      if (b == 0x0B || b == 0x0C || b == 0x1C) { i += 3; continue; }
      if (b == 0x0E || b == 0x1D || b == 0x1E) { i += 4 + (b == 0x0E ? 0 : 1); continue; }
      if (b == 0x1F) { i += 9; continue; }
      ++i;
    }
  };
  std::vector<uint16_t> empty_map;
  for (auto& ln : encoded_lines) scan_line(ln, false, empty_map);
  
  bool any_removed = false;
  for (size_t k = 0; k < symbols.size(); ++k) {
    if (!used[k]) {
      any_removed = true;
      break;
    }
  }
  if (!any_removed) return false;
  
  std::vector<std::string> compacted;
  std::vector<uint16_t> old_to_new(symbols.size(), 0);
  for (size_t k = 0; k < symbols.size(); ++k) {
    if (used[k]) {
      old_to_new[k] = static_cast<uint16_t>(compacted.size());
      compacted.push_back(std::move(symbols[k]));
    }
  }
  
  for (auto& ln : encoded_lines) scan_line(ln, true, old_to_new);
  symbols = std::move(compacted);
  return true;
}
}  // namespace amigasuite
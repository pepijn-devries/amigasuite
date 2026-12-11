#pragma once

#include <algorithm>
#include <cctype>
#include <cstddef>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <string>
#include <unordered_map>
#include <vector>

namespace amigasuite {

struct BasicTokenTable {
  std::unordered_map<uint16_t, std::string> by_code;
  std::unordered_map<std::string, uint16_t> by_word;
  
  static BasicTokenTable from_lookup(const std::vector<uint32_t>& codes,
                                     const std::vector<std::string>& words) {
    BasicTokenTable table;
    const size_t n = std::min(codes.size(), words.size());
    table.by_code.reserve(n);
    table.by_word.reserve(n);
    
    for (size_t i = 0; i < n; ++i) {
      const uint16_t key = static_cast<uint16_t>(codes[i] & 0xFFFFu);
      table.by_code[key] = words[i];
      
      std::string upper = words[i];
      for (char& ch : upper) {
        ch = static_cast<char>(std::toupper(static_cast<unsigned char>(ch)));
      }
      table.by_word[upper] = key;
    }
    return table;
  }
};

namespace detail {

inline uint16_t read_u16_be(const uint8_t* p) {
  return static_cast<uint16_t>((static_cast<uint16_t>(p[0]) << 8) | p[1]);
}

inline int16_t read_i16_be(const uint8_t* p) {
  return static_cast<int16_t>(read_u16_be(p));
}

inline int32_t read_i32_be(const uint8_t* p) {
  return static_cast<int32_t>(
    (static_cast<uint32_t>(p[0]) << 24) |
      (static_cast<uint32_t>(p[1]) << 16) |
      (static_cast<uint32_t>(p[2]) << 8) |
      static_cast<uint32_t>(p[3]));
}

inline void write_u16_be(std::vector<uint8_t>& out, uint16_t v) {
  out.push_back(static_cast<uint8_t>(v >> 8));
  out.push_back(static_cast<uint8_t>(v & 0xFFu));
}

inline void write_u32_be(std::vector<uint8_t>& out, uint32_t v) {
  out.push_back(static_cast<uint8_t>((v >> 24) & 0xFFu));
  out.push_back(static_cast<uint8_t>((v >> 16) & 0xFFu));
  out.push_back(static_cast<uint8_t>((v >> 8) & 0xFFu));
  out.push_back(static_cast<uint8_t>(v & 0xFFu));
}

inline void emit_token_code(std::vector<uint8_t>& out, uint16_t code) {
  out.push_back(static_cast<uint8_t>(code >> 8));
  if ((code & 0xFFu) != 0) {
    out.push_back(static_cast<uint8_t>(code & 0xFFu));
  }
}

inline uint16_t intern_basic_symbol(std::vector<std::string>& symbols,
                                    const std::string& name) {
  auto eq_ci = [](char a, char b) {
    return std::toupper(static_cast<unsigned char>(a)) ==
      std::toupper(static_cast<unsigned char>(b));
  };
  for (size_t i = 0; i < symbols.size(); ++i) {
    if (symbols[i].size() == name.size() &&
        std::equal(symbols[i].begin(), symbols[i].end(), name.begin(), eq_ci)) {
      return static_cast<uint16_t>(i);
    }
  }
  symbols.push_back(name);
  return static_cast<uint16_t>(symbols.size() - 1);
}

}  // namespace detail

inline std::vector<std::string> parse_basic_symbols(const uint8_t* data,
                                                    size_t len) {
  std::vector<std::string> out;
  size_t i = 0;
  while (i < len) {
    const uint8_t n = data[i++];
    if (n == 0 || i + n > len) break;
    out.emplace_back(reinterpret_cast<const char*>(data + i), n);
    i += n;
  }
  return out;
}

inline std::vector<uint8_t> encode_basic_symbols(
    const std::vector<std::string>& symbols) {
  std::vector<uint8_t> out;
  for (const auto& s : symbols) {
    const size_t n = std::min<size_t>(s.size(), 255);
    out.push_back(static_cast<uint8_t>(n));
    out.insert(out.end(), s.begin(), s.begin() + static_cast<std::ptrdiff_t>(n));
  }
  return out;
}

inline std::string decode_amiga_basic_tokens(
    const uint8_t* data, size_t len, const BasicTokenTable& table,
    const std::vector<std::string>& symbols) {
  if (len == 0) return {};
  
  std::string out(data[0], ' ');
  const size_t end = (len >= 3) ? (len - 2) : len;
  size_t i = 1;
  
  while (i < end) {
    const uint8_t b = data[i];
    
    if (b == '"') {
      out.push_back('"');
      ++i;
      while (i < end) {
        const char c = static_cast<char>(data[i++]);
        if (c != '\0') out.push_back(c);
        if (c == '"') break;
      }
      continue;
    }
    
    auto it = table.by_code.end();
    size_t step = 2;
    if (i + 1 < end) {
      it = table.by_code.find(detail::read_u16_be(data + i));
    }
    if (it == table.by_code.end()) {
      it = table.by_code.find(static_cast<uint16_t>(b) << 8);
      step = 1;
    }
    if (it != table.by_code.end()) {
      if ((it->second == "ELSE" || it->second == "REM" || it->second == "'") &&
          !out.empty() && out.back() == ':') {
          out.pop_back();
      }
      out += it->second;
      i += step;
      if (it->second == "REM" || it->second == "'") {
        out.append(reinterpret_cast<const char*>(data + i), end - i);
        break;
      }
      continue;
    }
    
    if (b >= 0x01 && b <= 0x03) {
      const size_t off = (b == 0x03) ? 2 : 1;
      if (i + off + 2 <= end) {
        const uint16_t idx = detail::read_u16_be(data + i + off);
        out += (idx < symbols.size()) ? symbols[idx]
        : ("SYM_" + std::to_string(idx));
        i += off + 2;
        continue;
      }
    }
    
    if (b >= 0x11 && b <= 0x1A) {
      out += std::to_string(b - 0x11);
      ++i;
    } else if (b == 0x0F && i + 1 < end) {
      out += std::to_string(data[i + 1]);
      i += 2;
    } else if (b == 0x1C && i + 2 < end) {
      out += std::to_string(detail::read_i16_be(data + i + 1));
      i += 3;
    } else if (b == 0x1E && i + 4 < end) {
      out += std::to_string(detail::read_i32_be(data + i + 1)) + "&";
      i += 5;
    } else if (b == 0x0C && i + 2 < end) {
      char buf[16];
      std::snprintf(buf, sizeof(buf), "&H%X", detail::read_u16_be(data + i + 1));
      out += buf;
      i += 3;
    } else if (b == 0x0B && i + 2 < end) {
      char buf[16];
      std::snprintf(buf, sizeof(buf), "&O%o", detail::read_u16_be(data + i + 1));
      out += buf;
      i += 3;
    } else if (b == 0x1D && i + 4 < end) {
      const uint32_t bits =
        (static_cast<uint32_t>(detail::read_u16_be(data + i + 1)) << 16) |
        detail::read_u16_be(data + i + 3);
      float f = 0.0f;
      std::memcpy(&f, &bits, sizeof(f));
      out += std::to_string(f);
      i += 5;
    } else if (b == 0x1F && i + 8 < end) {
      const uint64_t bits =
        (static_cast<uint64_t>(detail::read_u16_be(data + i + 1)) << 48) |
        (static_cast<uint64_t>(detail::read_u16_be(data + i + 3)) << 32) |
        (static_cast<uint64_t>(detail::read_u16_be(data + i + 5)) << 16) |
        detail::read_u16_be(data + i + 7);
      double d = 0.0;
      std::memcpy(&d, &bits, sizeof(d));
      out += std::to_string(d);
      i += 9;
    } else if (b == 0x08 && i + 3 < end) {
      i += 4;
    } else {
      out.push_back(static_cast<char>(b));
      ++i;
    }
  }
  
  return out;
}

inline std::vector<uint8_t> encode_amiga_basic_tokens(
    const std::string& line, const BasicTokenTable& table,
    std::vector<std::string>& symbols) {
  std::vector<uint8_t> out;
  size_t i = 0;
  while (i < line.size() && line[i] == ' ') ++i;
  out.push_back(static_cast<uint8_t>(std::min<size_t>(i, 255)));
  
  while (i < line.size()) {
    const char c = line[i];
    
    if (c == '"') {
      out.push_back('"');
      ++i;
      while (i < line.size()) {
        out.push_back(static_cast<uint8_t>(line[i]));
        if (line[i++] == '"') break;
      }
      continue;
    }
    
    if (c == '\'') {
      if (out.size() > 1) out.push_back(':');
      const auto it = table.by_word.find("'");
      if (it != table.by_word.end()) detail::emit_token_code(out, it->second);
      ++i;
      out.insert(out.end(), line.begin() + static_cast<std::ptrdiff_t>(i),
                 line.end());
      break;
    }
    
    if (std::isalpha(static_cast<unsigned char>(c))) {
      size_t j = i;
      while (j < line.size() &&
             (std::isalnum(static_cast<unsigned char>(line[j])) ||
             line[j] == '.')) {
        ++j;
      }
      if (j < line.size() && std::strchr("$%!#&", line[j]) != nullptr) ++j;
      
      const std::string word = line.substr(i, j - i);
      std::string upper = word;
      for (char& ch : upper) {
        ch = static_cast<char>(std::toupper(static_cast<unsigned char>(ch)));
      }
      
      const auto it = table.by_word.find(upper);
      if (it != table.by_word.end()) {
        if (upper == "REM" && out.size() > 1) out.push_back(':');
        detail::emit_token_code(out, it->second);
        i = j;
        if (upper == "REM") {
          out.insert(out.end(), line.begin() + static_cast<std::ptrdiff_t>(i),
                     line.end());
          break;
        }
        continue;
      }
      
      const uint8_t tag = (j < line.size() && line[j] == ':') ? 0x02 : 0x01;
      out.push_back(tag);
      detail::write_u16_be(out, detail::intern_basic_symbol(symbols, word));
      i = j;
      continue;
    }
    
    if (std::isdigit(static_cast<unsigned char>(c))) {
      size_t j = i;
      while (j < line.size() && std::isdigit(static_cast<unsigned char>(line[j]))) {
        ++j;
      }
      const long long v = std::strtoll(line.substr(i, j - i).c_str(), nullptr, 10);
      if (v >= 0 && v <= 9) {
        out.push_back(static_cast<uint8_t>(0x11 + v));
      } else if (v >= 10 && v <= 255) {
        out.push_back(0x0F);
        out.push_back(static_cast<uint8_t>(v));
      } else if (v >= -32768 && v <= 32767) {
        out.push_back(0x1C);
        detail::write_u16_be(out, static_cast<uint16_t>(static_cast<int16_t>(v)));
      } else {
        out.push_back(0x1E);
        detail::write_u32_be(out, static_cast<uint32_t>(static_cast<int32_t>(v)));
      }
      i = j;
      continue;
    }
    
    const std::string op(1, c);
    const auto it = table.by_word.find(op);
    if (it != table.by_word.end()) {
      detail::emit_token_code(out, it->second);
    } else {
      out.push_back(static_cast<uint8_t>(c));
    }
    ++i;
  }
  
  out.push_back(0x00);
  out.push_back(0x00);
  return out;
}
}  // namespace amigasuite
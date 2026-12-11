#pragma once

#include "amiga_basic_tokens.hpp"
#include <cstdint>
#include <cstddef>
#include <cstring>
#include <cstdio>
#include <cmath>
#include <string>
#include <vector>
#include <stdexcept>

#include "amigasuite/mapper.hpp" // reuses amigasuite::ByteView

namespace amigasuite {

// Big-endian byte buffer builder for encoding R values back to Amiga binary format
class ByteWriter {
public:
  std::vector<uint8_t> buf;
  
  void write_u8(uint8_t v) {
    buf.push_back(v);
  }
  
  void write_i8(int8_t v) {
    buf.push_back(static_cast<uint8_t>(v));
  }
  
  void write_u16_be(uint16_t v) {
    buf.push_back(static_cast<uint8_t>((v >> 8) & 0xFF));
    buf.push_back(static_cast<uint8_t>(v & 0xFF));
  }
  
  void write_i16_be(int16_t v) {
    write_u16_be(static_cast<uint16_t>(v));
  }
  
  void write_u32_be(uint32_t v) {
    buf.push_back(static_cast<uint8_t>((v >> 24) & 0xFF));
    buf.push_back(static_cast<uint8_t>((v >> 16) & 0xFF));
    buf.push_back(static_cast<uint8_t>((v >> 8)  & 0xFF));
    buf.push_back(static_cast<uint8_t>(v & 0xFF));
  }
  
  void write_i32_be(int32_t v) {
    write_u32_be(static_cast<uint32_t>(v));
  }
  
  void write_bytes(const uint8_t* src, size_t len) {
    buf.insert(buf.end(), src, src + len);
  }
  
  void write_zeros(size_t count) {
    buf.insert(buf.end(), count, 0x00);
  }
};

class Codec {
public:
  // --- Signed & Unsigned Integers ---
  static std::vector<int32_t> decode_i8(ByteView view, size_t offset, size_t byte_len) {
    std::vector<int32_t> out(byte_len);
    for (size_t i = 0; i < byte_len; ++i) {
      out[i] = static_cast<int8_t>(view.read_u8(offset + i));
    }
    return out;
  }
  
  static std::vector<int32_t> decode_u8(ByteView view, size_t offset, size_t byte_len) {
    std::vector<int32_t> out(byte_len);
    for (size_t i = 0; i < byte_len; ++i) {
      out[i] = static_cast<int32_t>(view.read_u8(offset + i));
    }
    return out;
  }
  
  static std::vector<int32_t> decode_i16(ByteView view, size_t offset, size_t byte_len) {
    if (byte_len % 2 != 0) throw std::invalid_argument("int16 byte_length must be a multiple of 2");
    size_t n = byte_len / 2;
    std::vector<int32_t> out(n);
    for (size_t i = 0; i < n; ++i) {
      out[i] = static_cast<int16_t>(view.read_u16_be(offset + i * 2));
    }
    return out;
  }
  
  static std::vector<int32_t> decode_u16(ByteView view, size_t offset, size_t byte_len) {
    if (byte_len % 2 != 0) throw std::invalid_argument("uint16 byte_length must be a multiple of 2");
    size_t n = byte_len / 2;
    std::vector<int32_t> out(n);
    for (size_t i = 0; i < n; ++i) {
      out[i] = static_cast<int32_t>(view.read_u16_be(offset + i * 2));
    }
    return out;
  }
  
  static std::vector<int32_t> decode_i32(ByteView view, size_t offset, size_t byte_len) {
    if (byte_len % 4 != 0) throw std::invalid_argument("int32 byte_length must be a multiple of 4");
    size_t n = byte_len / 4;
    std::vector<int32_t> out(n);
    for (size_t i = 0; i < n; ++i) {
      out[i] = static_cast<int32_t>(view.read_u32_be(offset + i * 4));
    }
    return out;
  }
  
  static std::vector<double> decode_u32(ByteView view, size_t offset, size_t byte_len) {
    if (byte_len % 4 != 0) throw std::invalid_argument("uint32 byte_length must be a multiple of 4");
    size_t n = byte_len / 4;
    std::vector<double> out(n);
    for (size_t i = 0; i < n; ++i) {
      out[i] = static_cast<double>(view.read_u32_be(offset + i * 4));
    }
    return out;
  }
  
  // --- Strings ---
  static std::string decode_string_ascii(ByteView view, size_t offset, size_t byte_len) {
    return view.read_ascii(offset, byte_len);
  }
  
  static std::string decode_string_null(ByteView view, size_t offset, size_t byte_len) {
    std::string raw = view.read_ascii(offset, byte_len);
    size_t nul = raw.find('\0');
    return (nul == std::string::npos) ? raw : raw.substr(0, nul);
  }
  
  static std::string decode_string_nullpadded(ByteView view, size_t offset, size_t byte_len) {
    std::string raw = view.read_ascii(offset, byte_len);
    while (!raw.empty() && raw.back() == '\0') {
      raw.pop_back();
    }
    return raw;
  }
  
  static std::vector<std::string> decode_string_pascal(ByteView view,
                                                       size_t offset,
                                                       size_t byte_length) {
    if (offset + byte_length > view.size) {
      throw std::out_of_range("Raw slice exceeds file size");
    }
    const uint8_t* p = view.data + offset;
    std::vector<std::string> out;
    size_t i = 0;
    while (i < byte_length) {
      const uint8_t n = p[i++];
      if (n == 0 || i + n > byte_length) break;
      out.emplace_back(reinterpret_cast<const char*>(p + i), n);
      i += n;
    }
    return out;
  }
  
  static std::vector<uint8_t> encode_string_pascal(
      const std::vector<std::string>& strings) {
    std::vector<uint8_t> out;
    for (const auto& s : strings) {
      if (s.size() > 255) {
        throw std::invalid_argument(
            "Pascal string exceeds 255-byte length prefix");
      }
      out.push_back(static_cast<uint8_t>(s.size()));
      out.insert(out.end(), s.begin(), s.end());
    }
    return out;
  }
  
  static std::vector<uint8_t> encode_string(const std::string& s,
                                            size_t fixed_len,
                                            bool require_null_terminator) {
    ByteWriter w;
    if (fixed_len == 0) {
      // Variable-width string (e.g., IFF ANNO / NAME)
      w.write_bytes(reinterpret_cast<const uint8_t*>(s.data()), s.size());
      if (require_null_terminator) w.write_u8(0x00);
      return w.buf;
    }
    size_t max_chars = require_null_terminator ? (fixed_len - 1) : fixed_len;
    if (s.size() > max_chars) {
      throw std::invalid_argument(
          "String length (" + std::to_string(s.size()) +
            ") exceeds fixed byte budget (" + std::to_string(max_chars) + ")"
      );
    }
    w.write_bytes(reinterpret_cast<const uint8_t*>(s.data()), s.size());
    w.write_zeros(fixed_len - s.size());
    return w.buf;
  }
  
  // --- Amiga Timeval (tv_secs: uint32, tv_micro: uint32) ---
  static double decode_timeval(ByteView view, size_t offset, size_t byte_len) {
    if (byte_len != 8) throw std::invalid_argument("amiga_timeval must be 8 bytes");
    uint32_t secs  = view.read_u32_be(offset);
    uint32_t micro = view.read_u32_be(offset + 4);
    return static_cast<double>(secs) + static_cast<double>(micro) / 1e6;
  }
  
  static std::vector<uint8_t> encode_timeval(double seconds) {
    if (seconds < 0.0) throw std::invalid_argument("amiga_timeval cannot be negative");
    uint32_t secs  = static_cast<uint32_t>(std::floor(seconds));
    uint32_t micro = static_cast<uint32_t>(std::llround((seconds - secs) * 1e6));
    if (micro >= 1000000) { secs += 1; micro -= 1000000; }
    ByteWriter w;
    w.write_u32_be(secs);
    w.write_u32_be(micro);
    return w.buf;
  }
  
  // --- Palettes: palette0 (12-bit 0x0RGB words) & rgb24 (24-bit R,G,B triplets) ---
  static std::vector<std::string> decode_palette0(ByteView view, size_t offset, size_t byte_len) {
    if (byte_len % 2 != 0) throw std::invalid_argument("palette0 byte_length must be even");
    size_t n = byte_len / 2;
    std::vector<std::string> hex(n);
    char buf[8];
    for (size_t i = 0; i < n; ++i) {
      uint16_t word = view.read_u16_be(offset + i * 2);
      uint8_t r = ((word >> 8) & 0x0F) * 0x11;
      uint8_t g = ((word >> 4) & 0x0F) * 0x11;
      uint8_t b = (word & 0x0F) * 0x11;
      std::snprintf(buf, sizeof(buf), "#%02X%02X%02X", r, g, b);
      hex[i] = buf;
    }
    return hex;
  }
  
  static std::vector<uint8_t> encode_palette0(const std::vector<std::string>& hex_colors) {
    ByteWriter w;
    for (const auto& h : hex_colors) {
      unsigned int r = 0, g = 0, b = 0;
      if (h.size() < 7 || h[0] != '#' ||
          std::sscanf(h.c_str() + 1, "%02x%02x%02x", &r, &g, &b) != 3) {
        throw std::invalid_argument("Invalid hex color for palette0: " + h);
      }
      uint16_t r4 = static_cast<uint16_t>((r + 8) / 17) & 0x0F;
      uint16_t g4 = static_cast<uint16_t>((g + 8) / 17) & 0x0F;
      uint16_t b4 = static_cast<uint16_t>((b + 8) / 17) & 0x0F;
      w.write_u16_be((r4 << 8) | (g4 << 4) | b4);
    }
    return w.buf;
  }
  
  static std::vector<std::string> decode_rgb24(ByteView view, size_t offset, size_t byte_len) {
    if (byte_len % 3 != 0) throw std::invalid_argument("rgb24 byte_length must be a multiple of 3");
    size_t n = byte_len / 3;
    std::vector<std::string> hex(n);
    char buf[8];
    for (size_t i = 0; i < n; ++i) {
      uint8_t r = view.read_u8(offset + i * 3);
      uint8_t g = view.read_u8(offset + i * 3 + 1);
      uint8_t b = view.read_u8(offset + i * 3 + 2);
      std::snprintf(buf, sizeof(buf), "#%02X%02X%02X", r, g, b);
      hex[i] = buf;
    }
    return hex;
  }
  
  static std::vector<uint8_t> encode_rgb24(const std::vector<std::string>& hex_colors) {
    ByteWriter w;
    for (const auto& h : hex_colors) {
      unsigned int r = 0, g = 0, b = 0;
      if (h.size() < 7 || h[0] != '#' ||
          std::sscanf(h.c_str() + 1, "%02x%02x%02x", &r, &g, &b) != 3) {
        throw std::invalid_argument("Invalid hex color for rgb24: " + h);
      }
      w.write_u8(static_cast<uint8_t>(r));
      w.write_u8(static_cast<uint8_t>(g));
      w.write_u8(static_cast<uint8_t>(b));
    }
    return w.buf;
  }
};

} // namespace amigasuite

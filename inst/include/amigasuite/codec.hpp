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
  
  // --- Bitmap Compression: IFF ILBM cmpByteRun1 (PackBits RLE) ---
  
  static std::vector<uint8_t> decompress_byterun1(
      ByteView view, size_t offset, size_t byte_len, size_t expected_bytes = 0) {
    if (offset + byte_len > view.size) {
      throw std::out_of_range("ByteRun1 slice exceeds buffer size");
    }
    const uint8_t* src = view.data + offset;
    std::vector<uint8_t> out;
    if (expected_bytes > 0) out.reserve(expected_bytes);
    
    size_t i = 0;
    while (i < byte_len) {
      if (expected_bytes > 0 && out.size() >= expected_bytes) break;
      int8_t n = static_cast<int8_t>(src[i++]);
      if (n >= 0) {
        size_t count = static_cast<size_t>(n) + 1;
        if (i + count > byte_len) {
          throw std::runtime_error("Truncated ByteRun1 literal run");
        }
        out.insert(out.end(), src + i, src + i + count);
        i += count;
      } else if (n >= -127) {
        size_t count = static_cast<size_t>(1 - n);
        if (i >= byte_len) {
          throw std::runtime_error("Truncated ByteRun1 repeat run");
        }
        uint8_t val = src[i++];
        out.insert(out.end(), count, val);
      }
      // n == -128 is a standard PackBits no-op
    }
    return out;
  }
  
  static std::vector<uint8_t> compress_byterun1_row(const uint8_t* row, size_t len) {
    std::vector<uint8_t> out;
    size_t i = 0;
    while (i < len) {
      // Check for a run of identical bytes (min length 3, max 128)
      size_t run = 1;
      while (i + run < len && run < 128 && row[i + run] == row[i]) {
        ++run;
      }
      if (run >= 3) {
        out.push_back(static_cast<uint8_t>(static_cast<int8_t>(1 - static_cast<int>(run))));
        out.push_back(row[i]);
        i += run;
      } else {
        // Collect literal run until next run of >= 3 identical bytes (max 128)
        size_t lit_start = i;
        size_t lit_len = 0;
        while (i < len && lit_len < 128) {
          size_t next_run = 1;
          while (i + next_run < len && next_run < 128 && row[i + next_run] == row[i]) {
            ++next_run;
          }
          if (next_run >= 3 && lit_len > 0) break;
          if (next_run >= 3 && lit_len == 0) break;
          ++i;
          ++lit_len;
        }
        out.push_back(static_cast<uint8_t>(lit_len - 1));
        out.insert(out.end(), row + lit_start, row + lit_start + lit_len);
      }
    }
    return out;
  }
  
  static std::vector<uint8_t> compress_byterun1(
      const uint8_t* data, size_t total_len, size_t row_bytes) {
    if (row_bytes == 0 || total_len % row_bytes != 0) {
      throw std::invalid_argument("total_len must be a positive multiple of row_bytes");
    }
    std::vector<uint8_t> out;
    size_t n_rows = total_len / row_bytes;
    for (size_t r = 0; r < n_rows; ++r) {
      auto packed = compress_byterun1_row(data + r * row_bytes, row_bytes);
      out.insert(out.end(), packed.begin(), packed.end());
    }
    return out;
  }
  
  // Encodes a single ANIM Op 5 (Byte Vertical Delta) chunk from two interleaved planar buffers
  static std::vector<uint8_t> encode_anim_op5(
      const uint8_t* prev,
      const uint8_t* curr,
      size_t buf_size,
      int width,
      int height,
      int num_planes) {
    size_t plane_row_bytes = static_cast<size_t>(((width + 15) / 16) * 2);
    size_t line_stride = plane_row_bytes * static_cast<size_t>(num_planes);
    size_t expected = line_stride * static_cast<size_t>(height);
    if (buf_size < expected) {
      throw std::invalid_argument("Planar buffers do not match width, height, and depth.");
    }
    
    int max_planes = std::min(num_planes, 16);
    ByteWriter out;
    out.write_zeros(64); // 16 x uint32_t big-endian plane offset table
    
    for (int p = 0; p < max_planes; ++p) {
      size_t plane_base = static_cast<size_t>(p) * plane_row_bytes;
      bool plane_changed = false;
      for (int r = 0; r < height && !plane_changed; ++r) {
        size_t off = static_cast<size_t>(r) * line_stride + plane_base;
        if (std::memcmp(prev + off, curr + off, plane_row_bytes) != 0) {
          plane_changed = true;
        }
      }
      if (!plane_changed) continue; // Offset stays 0
      
      uint32_t plane_offset = static_cast<uint32_t>(out.buf.size());
      size_t hdr_pos = static_cast<size_t>(p) * 4;
      out.buf[hdr_pos]     = static_cast<uint8_t>((plane_offset >> 24) & 0xFF);
      out.buf[hdr_pos + 1] = static_cast<uint8_t>((plane_offset >> 16) & 0xFF);
      out.buf[hdr_pos + 2] = static_cast<uint8_t>((plane_offset >> 8) & 0xFF);
      out.buf[hdr_pos + 3] = static_cast<uint8_t>(plane_offset & 0xFF);
      
      for (size_t col = 0; col < plane_row_bytes; ++col) {
        size_t op_count_pos = out.buf.size();
        out.write_u8(0); // Placeholder for op_count (0..255)
        uint8_t op_count = 0;
        
        bool col_changed = false;
        for (int r = 0; r < height; ++r) {
          size_t idx = static_cast<size_t>(r) * line_stride + plane_base + col;
          if (prev[idx] != curr[idx]) { col_changed = true; break; }
        }
        if (!col_changed) continue;
        
        int r = 0;
        while (r < height) {
          // 1. Count unchanged rows to skip (1..127)
          int skip = 0;
          while (r + skip < height && skip < 127) {
            size_t idx = static_cast<size_t>(r + skip) * line_stride + plane_base + col;
            if (prev[idx] != curr[idx]) break;
            ++skip;
          }
          if (skip > 0) {
            bool more_changes = false;
            for (int k = r + skip; k < height; ++k) {
              size_t idx = static_cast<size_t>(k) * line_stride + plane_base + col;
              if (prev[idx] != curr[idx]) { more_changes = true; break; }
            }
            if (!more_changes) break;
            if (op_count == 255) throw std::runtime_error("ANIM Op 5 column exceeded 255 operations.");
            out.write_u8(static_cast<uint8_t>(skip));
            ++op_count;
            r += skip;
            continue;
          }
          
          // 2. Vertical repeat run of >= 3 identical bytes (max 255)
          uint8_t first_val = curr[static_cast<size_t>(r) * line_stride + plane_base + col];
          int same = 1;
          while (r + same < height && same < 255) {
            size_t idx = static_cast<size_t>(r + same) * line_stride + plane_base + col;
            if (curr[idx] != first_val) break;
            ++same;
          }
          if (same >= 3) {
            if (op_count == 255) throw std::runtime_error("ANIM Op 5 column exceeded 255 operations.");
            out.write_u8(0x00);
            out.write_u8(static_cast<uint8_t>(same));
            out.write_u8(first_val);
            ++op_count;
            r += same;
            continue;
          }
          
          // 3. Literal vertical run (1..127 changed bytes)
          int lit = 0;
          while (r + lit < height && lit < 127) {
            size_t idx = static_cast<size_t>(r + lit) * line_stride + plane_base + col;
            if (lit > 0 && prev[idx] == curr[idx]) {
              if (r + lit + 1 >= height ||
                  prev[idx + line_stride] == curr[idx + line_stride]) {
                break;
              }
            }
            if (lit > 0 && r + lit + 2 < height) {
              uint8_t v0 = curr[idx];
              if (curr[idx + line_stride] == v0 &&
                  curr[idx + 2 * line_stride] == v0) {
                break;
              }
            }
            ++lit;
          }
          if (op_count == 255) throw std::runtime_error("ANIM Op 5 column exceeded 255 operations.");
          out.write_u8(static_cast<uint8_t>(0x80u | static_cast<uint8_t>(lit)));
          for (int k = 0; k < lit; ++k) {
            size_t idx = static_cast<size_t>(r + k) * line_stride + plane_base + col;
            out.write_u8(curr[idx]);
          }
          ++op_count;
          r += lit;
        }
        
        out.buf[op_count_pos] = op_count;
      }
    }
    
    return out.buf;
  }
  
  static std::vector<std::string> expand_ehb_palette(const std::vector<std::string>& cmap) {
    std::vector<std::string> ehb = cmap;
    ehb.resize(64, "#000000");
    char buf[8];
    for (size_t i = 0; i < 32 && i < cmap.size(); ++i) {
      unsigned int r = 0, g = 0, b = 0;
      if (cmap[i].size() >= 7 && cmap[i][0] == '#' &&
          std::sscanf(cmap[i].c_str() + 1, "%02x%02x%02x", &r, &g, &b) == 3) {
        std::snprintf(buf, sizeof(buf), "#%02X%02X%02X",
                      (r >> 1) & 0xFFu, (g >> 1) & 0xFFu, (b >> 1) & 0xFFu);
        ehb[32 + i] = buf;
      }
    }
    return ehb;
  }
  
  // Resolves HAM6 (depth=6) or HAM8 (depth=8) index matrix into packed 0x00RRGGBB ints
  static std::vector<int32_t> resolve_ham_rgb(
      const int32_t* idx_mat, int width, int height, int depth,
      const std::vector<std::string>& cmap) {
    int shift = (depth == 8) ? 6 : 4;
    uint32_t val_mask = (1u << shift) - 1u;
    
    std::vector<uint32_t> pal_rgb(1u << shift, 0);
    for (size_t i = 0; i < pal_rgb.size() && i < cmap.size(); ++i) {
      unsigned int r = 0, g = 0, b = 0;
      if (cmap[i].size() >= 7 && cmap[i][0] == '#' &&
          std::sscanf(cmap[i].c_str() + 1, "%02x%02x%02x", &r, &g, &b) == 3) {
        pal_rgb[i] = (r << 16) | (g << 8) | b;
      }
    }
    
    auto scale_channel = [depth](uint32_t v) -> uint8_t {
      return (depth == 8)
      ? static_cast<uint8_t>((v << 2) | (v >> 4))
        : static_cast<uint8_t>(v * 0x11);
    };
    
    std::vector<int32_t> out(static_cast<size_t>(width) * height);
    for (int y = 0; y < height; ++y) {
      uint32_t cur = pal_rgb[0]; // Resets to background color 0 at start of every scanline
      uint8_t r = (cur >> 16) & 0xFF;
      uint8_t g = (cur >> 8) & 0xFF;
      uint8_t b = cur & 0xFF;
      
      for (int x = 0; x < width; ++x) {
        size_t pos = static_cast<size_t>(y) + static_cast<size_t>(x) * height;
        uint32_t code = static_cast<uint32_t>(idx_mat[pos]);
        uint32_t ctrl = (code >> shift) & 0x03;
        uint32_t data = code & val_mask;
        
        if (ctrl == 0) {
          uint32_t c = pal_rgb[data];
          r = (c >> 16) & 0xFF;
          g = (c >> 8) & 0xFF;
          b = c & 0xFF;
        } else if (ctrl == 1) {
          b = scale_channel(data);
        } else if (ctrl == 2) {
          r = scale_channel(data);
        } else {
          g = scale_channel(data);
        }
        out[pos] = static_cast<int32_t>((static_cast<uint32_t>(r) << 16) |
          (static_cast<uint32_t>(g) << 8) |
          static_cast<uint32_t>(b));
      }
    }
    return out;
  }
  
  // Applies a single ANIM Op 5 (Byte Vertical Delta) chunk onto an interleaved planar buffer
  static void apply_anim_op5(const ByteView& dlta,
                             std::vector<uint8_t>& planar_buf,
                             int width,
                             int height,
                             int num_planes,
                             int stride_planes,
                             bool xor_mode) {
    if (dlta.size < 64) {
      throw std::invalid_argument("ANIM Op 5 DLTA chunk must be at least 64 bytes");
    }
    
    size_t plane_row_bytes = static_cast<size_t>(((width + 15) / 16) * 2);
    size_t line_stride = plane_row_bytes * static_cast<size_t>(stride_planes);
    int max_planes = std::min(num_planes, 16);
    
    for (int p = 0; p < max_planes; ++p) {
      uint32_t plane_ptr = dlta.read_u32_be(static_cast<size_t>(p) * 4);
      if (plane_ptr == 0) continue; // Plane unchanged in this frame
      
      size_t pos = static_cast<size_t>(plane_ptr);
      size_t plane_base = static_cast<size_t>(p) * plane_row_bytes;
      
      for (size_t col = 0; col < plane_row_bytes; ++col) {
        if (pos >= dlta.size) {
          throw std::out_of_range("Unexpected end of ANIM Op 5 plane stream");
        }
        uint8_t op_count = dlta.read_u8(pos++);
        int row = 0;
        
        for (uint8_t op = 0; op < op_count; ++op) {
          if (pos >= dlta.size) {
            throw std::out_of_range("Unexpected end of ANIM Op 5 op stream");
          }
          uint8_t code = dlta.read_u8(pos++);
          
          if (code == 0) {
            // Same-data run: count followed by 1 repeated byte
            if (pos + 2 > dlta.size) throw std::out_of_range("ANIM Op 5 Same run out of bounds");
            uint8_t count = dlta.read_u8(pos++);
            uint8_t val = dlta.read_u8(pos++);
            for (uint8_t k = 0; k < count; ++k) {
              if (row >= height) throw std::out_of_range("ANIM Op 5 Same run exceeded image height");
              size_t dst = static_cast<size_t>(row) * line_stride + plane_base + col;
              planar_buf[dst] = xor_mode ? (planar_buf[dst] ^ val) : val;
              ++row;
            }
          } else if (code < 0x80) {
            // Skip `code` unchanged vertical rows
            row += static_cast<int>(code);
          } else {
            // Uniq-data run: (code & 0x7F) literal bytes
            uint8_t count = code & 0x7Fu;
            if (pos + count > dlta.size) throw std::out_of_range("ANIM Op 5 Uniq run out of bounds");
            for (uint8_t k = 0; k < count; ++k) {
              if (row >= height) throw std::out_of_range("ANIM Op 5 Uniq run exceeded image height");
              uint8_t val = dlta.read_u8(pos++);
              size_t dst = static_cast<size_t>(row) * line_stride + plane_base + col;
              planar_buf[dst] = xor_mode ? (planar_buf[dst] ^ val) : val;
              ++row;
            }
          }
        }
      }
    }
  }
  
  // Generic dual-table rolling-counter XOR + additive bias stream cipher
  static std::vector<uint8_t> crypt_rolling_xor(
      const uint8_t* data,
      size_t len,
      const std::vector<uint8_t>& key1,
      const std::vector<uint8_t>& key2,
      bool decrypt = true,
      int c1_step = 1,
      int c2_step = 1) {
    if (key1.empty() || key2.empty()) {
      throw std::invalid_argument("Key tables for rolling XOR cipher cannot be empty.");
    }
    size_t n1 = key1.size();
    size_t n2 = key2.size();
    size_t c1 = n1;
    size_t c2 = n2;
    
    std::vector<uint8_t> out(len);
    for (size_t i = 0; i < len; ++i) {
      uint8_t ks = static_cast<uint8_t>(key1[c1 - 1] ^ key2[c2 - 1]);
      if (decrypt) {
        uint8_t unshifted = static_cast<uint8_t>(data[i] - static_cast<uint8_t>(c1));
        out[i] = static_cast<uint8_t>((unshifted ^ ks) + static_cast<uint8_t>(c2));
      } else {
        uint8_t unshifted = static_cast<uint8_t>(data[i] - static_cast<uint8_t>(c2));
        out[i] = static_cast<uint8_t>((unshifted ^ ks) + static_cast<uint8_t>(c1));
      }
      if (c1_step != 0) {
        c1 = (c1 == 1) ? n1 : (c1 - 1);
      }
      if (c2_step != 0) {
        c2 = (c2 == 1) ? n2 : (c2 - 1);
      }
    }
    return out;
  }
  
  // AmigaBASIC protected (SAVE ...,P) stream cipher (0xF4 payload)
  static std::vector<uint8_t> crypt_amiga_basic(
      const uint8_t* data,
      size_t len,
      bool decrypt = true) {
    static const std::vector<uint8_t> k1 = {
      0x24, 0xA2, 0x45, 0x24, 0x12, 0x51, 0x00, 0x75, 0x16, 0x38, 0x00
    };
    static const std::vector<uint8_t> k2 = {
      0x52, 0x04, 0x66, 0x71, 0x69, 0x73, 0x29, 0x00, 0x12, 0x51, 0x24, 0xA3, 0x44
    };
    return crypt_rolling_xor(data, len, k1, k2, decrypt, 1, 1);
  }
  
};

} // namespace amigasuite

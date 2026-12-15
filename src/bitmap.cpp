#include <amigasuite/amiga_bitmap.hpp>
#include <amigasuite/codec.hpp>
#include <cstring>
#include <vector>

namespace amigasuite {

cpp11::writable::integers_matrix<> decode_planar(
    cpp11::raws data, int width, int height, int depth,
    std::string layout, int plane_pick, int plane_on_off) {
  
  int words_per_row = (width + 15) / 16;
  int bytes_per_row = words_per_row * 2;
  int plane_bytes   = bytes_per_row * height;
  
  int max_target_planes = depth;
  int mask_union = plane_pick | plane_on_off;
  if (plane_pick != 0 || plane_on_off != 0) {
    int p = 0;
    while ((mask_union >> p) > 0) p++;
    if (p > max_target_planes) max_target_planes = p;
  } else {
    plane_pick = (depth >= 31) ? 0x7FFFFFFF : ((1 << depth) - 1);
  }
  
  cpp11::writable::integers_matrix<> out(height, width);
  int* out_ptr = INTEGER(out);
  const unsigned char* src = reinterpret_cast<const unsigned char*>(RAW(data));
  int n_bytes = data.size();
  
  int total_pixels = width * height;
  for (int i = 0; i < total_pixels; ++i) {
    out_ptr[i] = plane_on_off;
  }
  
  int src_plane = 0;
  for (int target_p = 0; target_p < max_target_planes; ++target_p) {
    if (((plane_pick >> target_p) & 1) == 0) continue;
    if (src_plane >= depth) break;
    
    int bit_mask = 1 << target_p;
    for (int y = 0; y < height; ++y) {
      for (int x = 0; x < width; ++x) {
        int byte_idx;
        if (layout == "sprite") {
          int word_col    = x >> 4;
          int pair_idx    = src_plane >> 1;
          int sub_plane   = src_plane & 1;
          int num_pairs   = (depth + 1) / 2;
          int strip_bytes = num_pairs * height * 4;
          int pair_bytes  = height * 4;
          byte_idx = (word_col * strip_bytes) + (pair_idx * pair_bytes) +
            (y * 4) + (sub_plane * 2) + ((x >> 3) & 1);
        } else if (layout == "interleaved") {
          byte_idx = (y * depth + src_plane) * bytes_per_row + (x >> 3);
        } else {
          byte_idx = (src_plane * plane_bytes) + (y * bytes_per_row) + (x >> 3);
        }
        
        if (byte_idx < n_bytes) {
          int bit = (src[byte_idx] >> (7 - (x & 7))) & 1;
          if (bit) out_ptr[y + x * height] |= bit_mask;
        }
      }
    }
    src_plane++;
  }
  
  return out;
}

cpp11::writable::raws encode_planar(
    cpp11::integers_matrix<> mat, int depth,
    std::string layout, int plane_pick) {
  
  int height = mat.nrow();
  int width  = mat.ncol();
  int words_per_row = (width + 15) / 16;
  int bytes_per_row = words_per_row * 2;
  int plane_bytes   = bytes_per_row * height;
  int total_bytes   = plane_bytes * depth;
  
  cpp11::writable::raws out(total_bytes);
  unsigned char* dst = reinterpret_cast<unsigned char*>(RAW(out));
  std::memset(dst, 0, total_bytes);
  
  if (plane_pick == 0) {
    plane_pick = (depth >= 31) ? 0x7FFFFFFF : ((1 << depth) - 1);
  }
  
  const int* mat_ptr = INTEGER(mat);
  int dst_plane = 0;
  for (int target_p = 0; target_p < 31 && dst_plane < depth; ++target_p) {
    if (((plane_pick >> target_p) & 1) == 0) continue;
    
    for (int y = 0; y < height; ++y) {
      for (int x = 0; x < width; ++x) {
        if ((mat_ptr[y + x * height] >> target_p) & 1) {
          int byte_idx;
          if (layout == "sprite") {
            int word_col    = x >> 4;
            int pair_idx    = dst_plane >> 1;
            int sub_plane   = dst_plane & 1;
            int num_pairs   = (depth + 1) / 2;
            int strip_bytes = num_pairs * height * 4;
            int pair_bytes  = height * 4;
            byte_idx = (word_col * strip_bytes) + (pair_idx * pair_bytes) +
              (y * 4) + (sub_plane * 2) + ((x >> 3) & 1);
          } else if (layout == "interleaved") {
            byte_idx = (y * depth + dst_plane) * bytes_per_row + (x >> 3);
          } else {
            byte_idx = (dst_plane * plane_bytes) + (y * bytes_per_row) + (x >> 3);
          }
          dst[byte_idx] |= (1 << (7 - (x & 7)));
        }
      }
    }
    dst_plane++;
  }
  
  return out;
}

} // namespace amigasuite

[[cpp11::register]]
SEXP cpp_decode_planar(
    cpp11::raws data, int width, int height, int depth,
    std::string layout, int plane_pick, int plane_on_off) {
  return cpp11::as_sexp(amigasuite::decode_planar(
      data, width, height, depth, layout, plane_pick, plane_on_off));
}

[[cpp11::register]]
SEXP cpp_encode_planar(
    cpp11::integers_matrix<> mat, int depth,
    std::string layout, int plane_pick) {
  return cpp11::as_sexp(amigasuite::encode_planar(
      mat, depth, layout, plane_pick));
}

[[cpp11::register]]
SEXP cpp_resolve_ham_rgb(cpp11::integers_matrix<> mat, int depth, cpp11::strings cmap) {
  std::vector<std::string> pal(cmap.size());
  for (R_xlen_t i = 0; i < cmap.size(); ++i) pal[i] = std::string(cmap[i]);
  auto rgb = amigasuite::Codec::resolve_ham_rgb(INTEGER(mat), mat.ncol(), mat.nrow(), depth, pal);
  return cpp11::as_sexp(rgb);
}

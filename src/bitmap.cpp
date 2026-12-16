#include <amigasuite/amiga_bitmap.hpp>
#include <amigasuite/codec.hpp>
#include <cstring>

namespace amigasuite {

inline Color3 rgb_to_lab(uint8_t r, uint8_t g, uint8_t b) {
  static float lut[256]; static bool init = false;
  if (!init) { for (int i = 0; i < 256; ++i) { float s = i / 255.f; lut[i] = (s <= 0.04045f) ? s / 12.92f : std::pow((s + 0.055f) / 1.055f, 2.4f); } init = true; }
  float rl = lut[r], gl = lut[g], bl = lut[b];
  auto f = [](float t) { return (t > 0.008856f) ? std::cbrtf(t) : (7.787f * t + 16.f / 116.f); };
  float x = f((0.4124564f * rl + 0.3575761f * gl + 0.1804375f * bl) / 0.95047f);
  float y = f( 0.2126729f * rl + 0.7151522f * gl + 0.0721750f * bl);
  float z = f((0.0193339f * rl + 0.1191920f * gl + 0.9503041f * bl) / 1.08883f);
  return {116.f * y - 16.f, 500.f * (x - y), 200.f * (y - z)};
}

inline uint8_t snap_channel(int v, int color_bits) {
  v = std::max(0, std::min(255, v));
  if (color_bits == 12) {
    int c4 = (v + 8) / 17;
    return static_cast<uint8_t>(std::max(0, std::min(15, c4)) * 17);
  }
  return static_cast<uint8_t>(v);
}

ColorSpace parse_color_space(const std::string& metric) {
  if (metric == "lab") return ColorSpace::LAB;
  throw std::invalid_argument("Unsupported color distance metric: " + metric);
}

Color3 to_metric_space(uint8_t r, uint8_t g, uint8_t b, ColorSpace space) {
  switch (space) {
  case ColorSpace::LAB: {
    static float lut[256];
    static bool init = false;
    if (!init) {
      for (int i = 0; i < 256; ++i) {
        float s = i / 255.0f;
        lut[i] = (s <= 0.04045f) ? (s / 12.92f) : std::pow((s + 0.055f) / 1.055f, 2.4f);
      }
      init = true;
    }
    float rl = lut[r], gl = lut[g], bl = lut[b];
    auto f = [](float t) {
      return (t > 0.008856f) ? std::cbrtf(t) : (7.787f * t + 16.0f / 116.0f);
    };
    float x = f((0.4124564f * rl + 0.3575761f * gl + 0.1804375f * bl) / 0.95047f);
    float y = f( 0.2126729f * rl + 0.7151522f * gl + 0.0721750f * bl);
    float z = f((0.0193339f * rl + 0.1191920f * gl + 0.9503041f * bl) / 1.08883f);
    return {116.0f * y - 16.0f, 500.0f * (x - y), 200.0f * (y - z)};
  }
  }
  return {static_cast<float>(r), static_cast<float>(g), static_cast<float>(b)};
}

float metric_dist_sq(const Color3& a, const Color3& b, ColorSpace /*space*/) {
  float d0 = a.c0 - b.c0;
  float d1 = a.c1 - b.c1;
  float d2 = a.c2 - b.c2;
  return d0 * d0 + d1 * d1 + d2 * d2;
}

std::vector<Rgb8> quantize_palette(
    const uint32_t* rgb_pixels, size_t n_pixels,
    int n_colors, int color_bits, ColorSpace space, float weight_power = 0.0f) {
  
  // In C++ (quantize_palette):
  if (std::isnan(weight_power) || weight_power < 0.0f || weight_power > 1.0f) {
    throw std::invalid_argument("weight_power must be between 0 and 1");
  }
  
  if (n_colors <= 0 || n_pixels == 0) return {};
  
  struct HistEntry {
    uint8_t r, g, b;
    uint32_t count;
    Color3 m;
  };
  
  // 1. Build histogram of hardware-snapped unique colors
  std::unordered_map<uint32_t, uint32_t> counts;
  counts.reserve(std::min<size_t>(n_pixels, 4096));
  for (size_t i = 0; i < n_pixels; ++i) {
    uint32_t px = rgb_pixels[i];
    uint8_t r = snap_channel((px >> 16) & 0xFF, color_bits);
    uint8_t g = snap_channel((px >> 8) & 0xFF, color_bits);
    uint8_t b = snap_channel(px & 0xFF, color_bits);
    uint32_t key = (static_cast<uint32_t>(r) << 16) |
      (static_cast<uint32_t>(g) << 8) | b;
    counts[key]++;
  }
  
  std::vector<HistEntry> entries;
  entries.reserve(counts.size());
  for (const auto& kv : counts) {
    uint8_t r = (kv.first >> 16) & 0xFF;
    uint8_t g = (kv.first >> 8) & 0xFF;
    uint8_t b = kv.first & 0xFF;
    entries.push_back({r, g, b, kv.second, to_metric_space(r, g, b, space)});
  }
  
  // Exact fast path if unique colors already fit in palette
  if (static_cast<int>(entries.size()) <= n_colors) {
    std::sort(entries.begin(), entries.end(),
              [](const HistEntry& a, const HistEntry& b) { return a.count > b.count; });
    std::vector<Rgb8> pal;
    pal.reserve(entries.size());
    for (const auto& e : entries) pal.push_back({e.r, e.g, e.b});
    return pal;
  }
  
  // 2. Median-Cut buckets over [start, end)
  struct Box {
    size_t start, end;
    int split_axis;
    float score;
  };
  
  auto compute_box = [&](size_t s, size_t e) -> Box {
    float min0 = entries[s].m.c0, max0 = min0;
    float min1 = entries[s].m.c1, max1 = min1;
    float min2 = entries[s].m.c2, max2 = min2;
    uint64_t weight = 0;
    for (size_t i = s; i < e; ++i) {
      min0 = std::min(min0, entries[i].m.c0); max0 = std::max(max0, entries[i].m.c0);
      min1 = std::min(min1, entries[i].m.c1); max1 = std::max(max1, entries[i].m.c1);
      min2 = std::min(min2, entries[i].m.c2); max2 = std::max(max2, entries[i].m.c2);
      weight += entries[i].count;
    }
    float d0 = max0 - min0, d1 = max1 - min1, d2 = max2 - min2;
    int axis = (d0 >= d1 && d0 >= d2) ? 0 : ((d1 >= d2) ? 1 : 2);
    float max_span = std::max({d0, d1, d2});
    // In compute_box inside quantize_palette():
    float w_factor = (weight_power > 0.0f)
      ? std::pow(static_cast<float>(weight), weight_power)
        : 1.0f;
    float score = (e - s > 1) ? (max_span * w_factor) : -1.0f;
    return {s, e, axis, score};
  };
  
  std::vector<Box> boxes;
  boxes.reserve(n_colors);
  boxes.push_back(compute_box(0, entries.size()));
  
  while (static_cast<int>(boxes.size()) < n_colors) {
    auto best_it = std::max_element(
      boxes.begin(), boxes.end(),
      [](const Box& a, const Box& b) { return a.score < b.score; });
    if (best_it == boxes.end() || best_it->score <= 0.0f) break;
    
    Box cur = *best_it;
    boxes.erase(best_it);
    
    int axis = cur.split_axis;
    std::sort(entries.begin() + cur.start, entries.begin() + cur.end,
              [axis](const HistEntry& a, const HistEntry& b) {
                float va = (axis == 0) ? a.m.c0 : ((axis == 1) ? a.m.c1 : a.m.c2);
                float vb = (axis == 0) ? b.m.c0 : ((axis == 1) ? b.m.c1 : b.m.c2);
                return va < vb;
              });
    
    float min_v = (axis == 0) ? entries[cur.start].m.c0
    : ((axis == 1) ? entries[cur.start].m.c1 : entries[cur.start].m.c2);
    float max_v = (axis == 0) ? entries[cur.end - 1].m.c0
    : ((axis == 1) ? entries[cur.end - 1].m.c1 : entries[cur.end - 1].m.c2);
    float mid_val = 0.5f * (min_v + max_v);
    
    size_t mid = cur.start + 1;
    while (mid < cur.end - 1) {
      float v = (axis == 0) ? entries[mid].m.c0
      : ((axis == 1) ? entries[mid].m.c1 : entries[mid].m.c2);
      if (v >= mid_val) break;
      ++mid;
    }
    
    boxes.push_back(compute_box(cur.start, mid));
    boxes.push_back(compute_box(mid, cur.end));
  }
  
  // 3. Weighted RGB centroid per bucket, snapped to Amiga hardware precision
  struct WeightedPal { Rgb8 rgb; uint64_t weight; };
  std::vector<WeightedPal> raw_pal;
  raw_pal.reserve(boxes.size());
  
  for (const auto& bx : boxes) {
    double sr = 0.0, sg = 0.0, sb = 0.0;
    double w = 0.0;
    for (size_t i = bx.start; i < bx.end; ++i) {
      double c = (weight_power > 0.0f)
      ? std::pow(static_cast<double>(entries[i].count), static_cast<double>(weight_power))
        : 1.0;
      sr += entries[i].r * c;
      sg += entries[i].g * c;
      sb += entries[i].b * c;
      w  += c;
    }
    if (w > 0.0) {
      Rgb8 col{
        snap_channel(static_cast<int>(std::llround(sr / w)), color_bits),
        snap_channel(static_cast<int>(std::llround(sg / w)), color_bits),
        snap_channel(static_cast<int>(std::llround(sb / w)), color_bits)
      };
      raw_pal.push_back({col, static_cast<uint64_t>(std::llround(w))});
    }
  }
  
  // Sort most frequent palette entries first
  std::sort(raw_pal.begin(), raw_pal.end(),
            [](const WeightedPal& a, const WeightedPal& b) { return a.weight > b.weight; });
  
  std::vector<Rgb8> pal;
  pal.reserve(raw_pal.size());
  for (const auto& wp : raw_pal) pal.push_back(wp.rgb);
  return pal;
}

std::vector<int32_t> encode_bitmap_pixels(
    const uint32_t* rgb_pixels, int width, int height,
    const std::string& mode, int depth,
    const std::vector<Rgb8>& palette,
    const std::string& dither, ColorSpace space) {
  
  const size_t total = static_cast<size_t>(width) * height;
  std::vector<int32_t> out(total, 0);
  
  if (mode == "direct") {
    for (size_t i = 0; i < total; ++i) {
      out[i] = static_cast<int32_t>(rgb_pixels[i] & 0x00FFFFFFu);
    }
    return out;
  }
  
  // Build effective search palette (expand 32 -> 64 entries for EHB)
  std::vector<Rgb8> eff_pal = palette;
  if (mode == "ehb") {
    size_t base_n = std::min<size_t>(eff_pal.size(), 32);
    eff_pal.resize(64, {0, 0, 0});
    for (size_t i = 0; i < base_n; ++i) {
      eff_pal[32 + i] = {
        static_cast<uint8_t>(eff_pal[i].r >> 1),
        static_cast<uint8_t>(eff_pal[i].g >> 1),
        static_cast<uint8_t>(eff_pal[i].b >> 1)
      };
    }
  }
  
  std::vector<Color3> pal_m(eff_pal.size());
  for (size_t i = 0; i < eff_pal.size(); ++i) {
    pal_m[i] = to_metric_space(eff_pal[i].r, eff_pal[i].g, eff_pal[i].b, space);
  }
  
  // Error-diffusion kernel table (row offset dy, col offset dx, weight)
  struct Tap { int dy, dx; float w; };
  std::vector<Tap> taps;
  float denom = 1.0f;
  if (dither == "floyd-steinberg") {
    denom = 16.0f;
    taps = {{0, 1, 7}, {1, -1, 3}, {1, 0, 5}, {1, 1, 1}};
  } else if (dither == "atkinson") {
    denom = 8.0f;
    taps = {{0, 1, 1}, {0, 2, 1}, {1, -1, 1}, {1, 0, 1}, {1, 1, 1}, {2, 0, 1}};
  } else if (dither == "jjn") {
    denom = 48.0f;
    taps = {{0,1,7},{0,2,5},{1,-2,3},{1,-1,5},{1,0,7},{1,1,5},{1,2,3},
            {2,-2,1},{2,-1,3},{2,0,5},{2,1,3},{2,2,1}};
  } else if (dither == "stucki") {
    denom = 42.0f;
    taps = {{0,1,8},{0,2,4},{1,-2,2},{1,-1,4},{1,0,8},{1,1,4},{1,2,2},
            {2,-2,1},{2,-1,2},{2,0,4},{2,1,2},{2,2,1}};
  } else if (dither == "burkes") {
    denom = 32.0f;
    taps = {{0,1,8},{0,2,4},{1,-2,2},{1,-1,4},{1,0,8},{1,1,4},{1,2,2}};
  } else if (dither == "sierra") {
    denom = 32.0f;
    taps = {{0,1,5},{0,2,3},{1,-2,2},{1,-1,4},{1,0,5},{1,1,4},{1,2,2},
            {2,-1,2},{2,0,3},{2,1,2}};
  } else if (dither == "two-row-sierra") {
    denom = 16.0f;
    taps = {{0,1,4},{0,2,3},{1,-2,1},{1,-1,2},{1,0,3},{1,1,2},{1,2,1}};
  } else if (dither == "sierra-lite") {
    denom = 4.0f;
    taps = {{0,1,2},{1,-1,1},{1,0,1}};
  } else if (dither != "none") {
    throw std::invalid_argument("Unsupported dither kernel: " + dither);
  }
  
  // Working float RGB buffer in column-major order [y + x * height]
  std::vector<float> buf_r(total), buf_g(total), buf_b(total);
  for (size_t i = 0; i < total; ++i) {
    buf_r[i] = static_cast<float>((rgb_pixels[i] >> 16) & 0xFF);
    buf_g[i] = static_cast<float>((rgb_pixels[i] >> 8) & 0xFF);
    buf_b[i] = static_cast<float>(rgb_pixels[i] & 0xFF);
  }
  
  const bool is_ham = (mode == "ham6" || mode == "ham8");
  const int ham_shift = (depth == 8) ? 6 : 4;
  const int ham_levels = 1 << ham_shift;
  
  for (int y = 0; y < height; ++y) {
    Rgb8 prev = eff_pal.empty() ? Rgb8{0, 0, 0} : eff_pal[0];
    
    // <--- UPDATED: serpentine on odd rows for indexed/EHB; left-to-right for HAM
    int dir     = (!is_ham && (y % 2 == 1)) ? -1 : 1;
    int x_start = (dir == 1) ? 0 : (width - 1);
    int x_end   = (dir == 1) ? width : -1;
    
    for (int x = x_start; x != x_end; x += dir) {
      size_t pos = static_cast<size_t>(y) + static_cast<size_t>(x) * height;
      uint8_t tr = static_cast<uint8_t>(std::max(0.0f, std::min(255.0f, std::round(buf_r[pos]))));
      uint8_t tg = static_cast<uint8_t>(std::max(0.0f, std::min(255.0f, std::round(buf_g[pos]))));
      uint8_t tb = static_cast<uint8_t>(std::max(0.0f, std::min(255.0f, std::round(buf_b[pos]))));
      Color3 target_m = to_metric_space(tr, tg, tb, space);
      
      float best_dist = std::numeric_limits<float>::max();
      int32_t best_code = 0;
      Rgb8 chosen{0, 0, 0};
      
      // 1. Evaluate direct palette candidates (ctrl = 0 in HAM, or all entries in indexed/EHB)
      size_t pal_limit = is_ham ? std::min<size_t>(eff_pal.size(), ham_levels) : eff_pal.size();
      for (size_t i = 0; i < pal_limit; ++i) {
        float d = metric_dist_sq(target_m, pal_m[i], space);
        if (d < best_dist) {
          best_dist = d;
          best_code = static_cast<int32_t>(i);
          chosen = eff_pal[i];
        }
      }
      
      // 2. For HAM6/HAM8, also evaluate single-channel modifications (1=Blue, 2=Red, 3=Green)
      if (is_ham) {
        for (int v = 0; v < ham_levels; ++v) {
          uint8_t ch = (depth == 8)
          ? static_cast<uint8_t>((v << 2) | (v >> 4))
            : static_cast<uint8_t>(v * 0x11);
          
          // ctrl = 1: Modify Blue
          float d_b = metric_dist_sq(target_m, to_metric_space(prev.r, prev.g, ch, space), space);
          if (d_b < best_dist) {
            best_dist = d_b;
            best_code = (1 << ham_shift) | v;
            chosen = {prev.r, prev.g, ch};
          }
          // ctrl = 2: Modify Red
          float d_r = metric_dist_sq(target_m, to_metric_space(ch, prev.g, prev.b, space), space);
          if (d_r < best_dist) {
            best_dist = d_r;
            best_code = (2 << ham_shift) | v;
            chosen = {ch, prev.g, prev.b};
          }
          // ctrl = 3: Modify Green
          float d_g = metric_dist_sq(target_m, to_metric_space(prev.r, ch, prev.b, space), space);
          if (d_g < best_dist) {
            best_dist = d_g;
            best_code = (3 << ham_shift) | v;
            chosen = {prev.r, ch, prev.b};
          }
        }
        prev = chosen;
      }
      
      out[pos] = best_code;
      
      // 3. Diffuse clamped quantization error to forward neighbors (serpentine) <--- UPDATED
      if (!taps.empty()) {
        auto clamp_err = [](float e) { return std::max(-128.0f, std::min(128.0f, e)); };
        auto clamp_buf = [](float v) { return std::max(-64.0f, std::min(319.0f, v)); };
        float er = clamp_err(buf_r[pos] - static_cast<float>(chosen.r));
        float eg = clamp_err(buf_g[pos] - static_cast<float>(chosen.g));
        float eb = clamp_err(buf_b[pos] - static_cast<float>(chosen.b));
        for (const auto& t : taps) {
          int ny = y + t.dy;
          int nx = x + dir * t.dx;
          if (ny >= 0 && ny < height && nx >= 0 && nx < width) {
            size_t npos = static_cast<size_t>(ny) + static_cast<size_t>(nx) * height;
            float scale = t.w / denom;
            buf_r[npos] = clamp_buf(buf_r[npos] + er * scale);
            buf_g[npos] = clamp_buf(buf_g[npos] + eg * scale);
            buf_b[npos] = clamp_buf(buf_b[npos] + eb * scale);
          }
        }
      }
    }
  }
  
  return out;
}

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

[[cpp11::register]]
SEXP cpp_quantize_palette(
    cpp11::integers rgb_pixels, int n_colors,
    int color_bits = 12, std::string metric = "lab", float weight_power = 0) {
  
  amigasuite::ColorSpace space = amigasuite::parse_color_space(metric);
  const uint32_t* px_ptr = reinterpret_cast<const uint32_t*>(INTEGER(rgb_pixels));
  auto pal = amigasuite::quantize_palette(
    px_ptr, static_cast<size_t>(rgb_pixels.size()), n_colors, color_bits, space,
    weight_power);
  
  cpp11::writable::strings out(pal.size());
  char buf[8];
  for (size_t i = 0; i < pal.size(); ++i) {
    std::snprintf(buf, sizeof(buf), "#%02X%02X%02X", pal[i].r, pal[i].g, pal[i].b);
    out[i] = buf;
  }
  return cpp11::as_sexp(out);
}

[[cpp11::register]]
SEXP cpp_encode_bitmap(
    cpp11::integers_matrix<> rgb_mat,
    std::string mode = "indexed",
    int depth = 4,
    cpp11::strings palette = cpp11::strings(),
    std::string dither = "none",
    int color_bits = 12,
    std::string metric = "lab",
    float weight_power = 0.25f) {
  
  int height = rgb_mat.nrow();
  int width  = rgb_mat.ncol();
  const uint32_t* px_ptr = reinterpret_cast<const uint32_t*>(INTEGER(rgb_mat));
  size_t total = static_cast<size_t>(width) * height;
  
  amigasuite::ColorSpace space = amigasuite::parse_color_space(metric);
  if (mode == "ham6") { depth = 6; color_bits = 12; }
  else if (mode == "ham8") { depth = 8; color_bits = 24; }
  else if (mode == "ehb") { depth = 6; }
  else if (mode == "direct") { depth = 24; }
  
  std::vector<amigasuite::Rgb8> pal;
  if (mode != "direct") {
    if (palette.size() > 0) {
      pal.reserve(palette.size());
      for (R_xlen_t i = 0; i < palette.size(); ++i) {
        std::string h(palette[i]);
        unsigned int r = 0, g = 0, b = 0;
        if (h.size() < 7 || h[0] != '#' ||
            std::sscanf(h.c_str() + 1, "%02x%02x%02x", &r, &g, &b) != 3) {
          throw std::invalid_argument("Invalid hex color in palette: " + h);
        }
        pal.push_back({
          amigasuite::snap_channel(r, color_bits),
          amigasuite::snap_channel(g, color_bits),
          amigasuite::snap_channel(b, color_bits)
        });
      }
    } else {
      int n_colors = (mode == "ehb") ? 32 : ((mode == "ham6") ? 16 : ((mode == "ham8") ? 64 : (1 << depth)));
      pal = amigasuite::quantize_palette(px_ptr, total, n_colors, color_bits, space, weight_power);
    }
  }
  
  auto idx_vec = amigasuite::encode_bitmap_pixels(
    px_ptr, width, height, mode, depth, pal, dither, space);
  
  cpp11::writable::integers_matrix<> mat(height, width);
  std::memcpy(INTEGER(mat), idx_vec.data(), total * sizeof(int32_t));
  
  SEXP pal_sexp = R_NilValue;
  if (!pal.empty()) {
    cpp11::writable::strings pal_out(pal.size());
    char buf[8];
    for (size_t i = 0; i < pal.size(); ++i) {
      std::snprintf(buf, sizeof(buf), "#%02X%02X%02X", pal[i].r, pal[i].g, pal[i].b);
      pal_out[i] = buf;
    }
    pal_sexp = pal_out;
  }
  
  using namespace cpp11::literals;
  return cpp11::as_sexp(cpp11::writable::list({
    "data"_nm    = mat,
      "palette"_nm = pal_sexp
  }));
}

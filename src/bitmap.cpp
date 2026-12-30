#include <amigasuite/amiga_bitmap.hpp>
#include <amigasuite/codec.hpp>
#include <cstring>

namespace amigasuite {

inline uint8_t snap_channel(int v, int colour_bits) {
  v = std::max(0, std::min(255, v));
  if (colour_bits == 12) {
    int c4 = (v + 8) / 17;
    return static_cast<uint8_t>(std::max(0, std::min(15, c4)) * 17);
  }
  return static_cast<uint8_t>(v);
}

ColorSpace parse_color_space(const std::string& metric) {
  if (metric == "lab") return ColorSpace::LAB;
  if (metric == "sqrt-rgb") return ColorSpace::SQRT_RGB;
  if (metric == "rgb") return ColorSpace::RGB;
  throw std::invalid_argument("Unsupported color distance metric: " + metric);
}

Color3 to_metric_space(uint8_t r, uint8_t g, uint8_t b, ColorSpace space) {
  auto snap_f = [](float v) { return std::round(v * 10000.0f) * 0.0001f; };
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
    return {snap_f(116.0f * y - 16.0f), snap_f(500.0f * (x - y)), snap_f(200.0f * (y - z))};
  }
  case ColorSpace::SQRT_RGB:
    return {snap_f(std::sqrt(r * 255.0f)), snap_f(std::sqrt(g * 255.0f)), snap_f(std::sqrt(b * 255.0f))};
  case ColorSpace::RGB:
    return {static_cast<float>(r), static_cast<float>(g), static_cast<float>(b)};
  }
  return {static_cast<float>(r), static_cast<float>(g), static_cast<float>(b)};
}

float metric_dist_sq(const Color3& a, const Color3& b, ColorSpace /* space */) {
  double d0 = static_cast<double>(a.c0) - static_cast<double>(b.c0);
  double d1 = static_cast<double>(a.c1) - static_cast<double>(b.c1);
  double d2 = static_cast<double>(a.c2) - static_cast<double>(b.c2);
  double sum = d0 * d0 + d1 * d1 + d2 * d2;
  return static_cast<float>(std::round(sum * 100.0) * 0.01);
}

std::vector<Rgb8> quantise_palette(
    const uint32_t* rgb_pixels, size_t n_pixels,
    int n_colours, int colour_bits, ColorSpace space, float weight_power = 0.0f) {
  
  // In C++ (quantise_palette):
  if (std::isnan(weight_power) || weight_power < 0.0f || weight_power > 1.0f) {
    throw std::invalid_argument("weight_power must be between 0 and 1");
  }
  
  if (n_colours <= 0 || n_pixels == 0) return {};
  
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
    uint8_t r = snap_channel((px >> 16) & 0xFF, colour_bits);
    uint8_t g = snap_channel((px >> 8) & 0xFF, colour_bits);
    uint8_t b = snap_channel(px & 0xFF, colour_bits);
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
  
  // Deterministic order across std::unordered_map implementations (libc++ vs libstdc++)
  std::sort(entries.begin(), entries.end(), [](const HistEntry& a, const HistEntry& b) {
    uint32_t ka = (uint32_t(a.r) << 16) | (uint32_t(a.g) << 8) | a.b;
    uint32_t kb = (uint32_t(b.r) << 16) | (uint32_t(b.g) << 8) | b.b;
    return ka < kb;
  });
  
  // Exact fast path if unique colors already fit in palette
  if (static_cast<int>(entries.size()) <= n_colours) {
    std::stable_sort(entries.begin(), entries.end(),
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
    // In compute_box inside quantise_palette():
    float w_factor = (weight_power > 0.0f)
      ? std::pow(static_cast<float>(weight), weight_power)
        : 1.0f;
    float score = (e - s > 1) ? (max_span * w_factor) : -1.0f;
    return {s, e, axis, score};
  };
  
  std::vector<Box> boxes;
  boxes.reserve(n_colours);
  boxes.push_back(compute_box(0, entries.size()));
  
  while (static_cast<int>(boxes.size()) < n_colours) {
    auto best_it = std::max_element(
      boxes.begin(), boxes.end(),
      [](const Box& a, const Box& b) { return a.score < b.score; });
    if (best_it == boxes.end() || best_it->score <= 0.0f) break;
    
    Box cur = *best_it;
    boxes.erase(best_it);
    
    int axis = cur.split_axis;
    std::stable_sort(entries.begin() + cur.start, entries.begin() + cur.end,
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
        snap_channel(static_cast<int>(std::llround(sr / w)), colour_bits),
        snap_channel(static_cast<int>(std::llround(sg / w)), colour_bits),
        snap_channel(static_cast<int>(std::llround(sb / w)), colour_bits)
      };
      raw_pal.push_back({col, static_cast<uint64_t>(std::llround(w))});
    }
  }
  
  // Sort most frequent palette entries first
  std::stable_sort(raw_pal.begin(), raw_pal.end(),
                   [](const WeightedPal& a, const WeightedPal& b) { return a.weight > b.weight; });
  
  std::vector<Rgb8> pal;
  pal.reserve(raw_pal.size());
  for (const auto& wp : raw_pal) pal.push_back(wp.rgb);
  return pal;
}

std::vector<Rgb8> seed_ham_centers(const std::vector<Rgb8>& u,
                                   const std::vector<double>& w,
                                   int k,
                                   ColorSpace space) {
  std::vector<Color3> um(u.size());
  for (size_t i = 0; i < u.size(); ++i) {
    um[i] = to_metric_space(u[i].r, u[i].g, u[i].b, space);
  }
  
  size_t first_idx = static_cast<size_t>(std::max_element(w.begin(), w.end()) - w.begin());
  std::vector<Rgb8> c{u[first_idx]};
  std::vector<double> md(u.size(), 1e30);
  
  while (static_cast<int>(c.size()) < k) {
    cpp11::check_user_interrupt();
    Color3 last_m = to_metric_space(c.back().r, c.back().g, c.back().b, space);
    size_t bi = 0;
    double bs = -1.0;
    
    for (size_t i = 0; i < u.size(); ++i) {
      double d = static_cast<double>(metric_dist_sq(um[i], last_m, space));
      md[i] = std::min(md[i], d);
      if (w[i] * md[i] > bs) {
        bs = w[i] * md[i];
        bi = i;
      }
    }
    
    if (bs <= 0.0) break;
    c.push_back(u[bi]);
  }
  
  return c;
}

void refine_ham_centers(std::vector<Rgb8>& c,
                        const std::vector<Rgb8>& u,
                        const std::vector<double>& w,
                        int colour_bits,
                        ColorSpace space) {
  std::vector<Color3> um(u.size());
  for (size_t i = 0; i < u.size(); ++i) {
    um[i] = to_metric_space(u[i].r, u[i].g, u[i].b, space);
  }
  
  for (int it = 0; it < 12; ++it) {
    cpp11::check_user_interrupt();
    std::vector<Color3> cm(c.size());
    for (size_t j = 0; j < c.size(); ++j) {
      cm[j] = to_metric_space(c[j].r, c[j].g, c[j].b, space);
    }
    
    std::vector<double> sr(c.size(), 0.0);
    std::vector<double> sg(c.size(), 0.0);
    std::vector<double> sb(c.size(), 0.0);
    std::vector<double> sw(c.size(), 0.0);
    
    for (size_t i = 0; i < u.size(); ++i) {
      size_t bj = 0;
      float bd = std::numeric_limits<float>::max();
      for (size_t j = 0; j < c.size(); ++j) {
        float d = metric_dist_sq(um[i], cm[j], space);
        if (d < bd) {
          bd = d;
          bj = j;
        }
      }
      sr[bj] += static_cast<double>(u[i].r) * w[i];
      sg[bj] += static_cast<double>(u[i].g) * w[i];
      sb[bj] += static_cast<double>(u[i].b) * w[i];
      sw[bj] += w[i];
    }
    
    bool changed = false;
    for (size_t j = 0; j < c.size(); ++j) {
      if (sw[j] > 0.0) {
        Rgb8 next_c{
          snap_channel(static_cast<int>(std::llround(sr[j] / sw[j])), colour_bits),
          snap_channel(static_cast<int>(std::llround(sg[j] / sw[j])), colour_bits),
          snap_channel(static_cast<int>(std::llround(sb[j] / sw[j])), colour_bits)
        };
        if (next_c.r != c[j].r || next_c.g != c[j].g || next_c.b != c[j].b) {
          c[j] = next_c;
          changed = true;
        }
      }
    }
    if (!changed) break;
  }
}

std::vector<Rgb8> quantise_ham_palette(const uint32_t* px, int width, int height,
                                       int n_colours, int colour_bits, ColorSpace space) {
  if (n_colours <= 0 || width <= 0 || height <= 0) return {};
  
  // 1. Score pixels by multi-channel horizontal transitions and track x=0 border colors
  std::unordered_map<uint32_t, double> wt;
  std::unordered_map<uint32_t, uint32_t> border_cnt;
  for (int y = 0; y < height; ++y) {
    uint8_t pr = 0, pg = 0, pb = 0;
    for (int x = 0; x < width; ++x) {
      uint32_t c = px[static_cast<size_t>(y) + static_cast<size_t>(x) * height];
      uint8_t r = snap_channel((c >> 16) & 0xFF, colour_bits);
      uint8_t g = snap_channel((c >> 8) & 0xFF, colour_bits);
      uint8_t b = snap_channel(c & 0xFF, colour_bits);
      uint32_t key = (static_cast<uint32_t>(r) << 16) | (static_cast<uint32_t>(g) << 8) | b;
      double score = 1.0;
      if (x == 0) {
        border_cnt[key]++;
      } else {
        int d[3] = {std::abs(int(r) - pr), std::abs(int(g) - pg), std::abs(int(b) - pb)};
        std::sort(d, d + 3);
        score += static_cast<double>(d[0] * d[0] + d[1] * d[1]);
      }
      wt[key] += score;
      pr = r; pg = g; pb = b;
    }
  }
  
  std::vector<std::pair<uint32_t, double>> wt_items(wt.begin(), wt.end());
  std::sort(wt_items.begin(), wt_items.end(),
            [](const auto& a, const auto& b) { return a.first < b.first; });
  std::vector<Rgb8> u;
  std::vector<double> wv;
  u.reserve(wt_items.size());
  wv.reserve(wt_items.size());
  for (const auto& kv : wt_items) {
    u.push_back({uint8_t(kv.first >> 16), uint8_t(kv.first >> 8), uint8_t(kv.first)});
    wv.push_back(kv.second);
  }
  if (u.empty()) return {};
  auto pal = seed_ham_centers(u, wv, std::min<int>(n_colours, u.size()), space);
  refine_ham_centers(pal, u, wv, colour_bits, space);
  if (!border_cnt.empty()) {
    uint32_t bk = std::max_element(border_cnt.begin(), border_cnt.end(), [](const auto& a, const auto& b) {
      return (a.second != b.second) ? (a.second < b.second) : (a.first > b.first);
    })->first;
    int br = (bk >> 16) & 0xFF, bg = (bk >> 8) & 0xFF, bb = bk & 0xFF;
    size_t bi = 0; int bd = 1 << 30;
    for (size_t j = 0; j < pal.size(); ++j) {
      int d = (int(pal[j].r) - br) * (int(pal[j].r) - br) + (int(pal[j].g) - bg) * (int(pal[j].g) - bg) + (int(pal[j].b) - bb) * (int(pal[j].b) - bb);
      if (d < bd) { bd = d; bi = j; }
    }
    std::swap(pal[0], pal[bi]);
  }
  return pal;
}

std::vector<Rgb8> quantise_ehb_palette(const uint32_t* px, size_t n_pixels,
                                       int colour_bits, ColorSpace space, float wp) {
  auto cands = quantise_palette(px, n_pixels, 64, colour_bits, space, wp);
  if (cands.size() <= 32) return cands;
  
  std::vector<Color3> cm(cands.size());
  for (size_t i = 0; i < cands.size(); ++i) {
    cm[i] = to_metric_space(cands[i].r, cands[i].g, cands[i].b, space);
  }
  
  std::vector<bool> covered(cands.size(), false);
  std::vector<Rgb8> base_pal;
  base_pal.reserve(32);
  
  auto mark_covered = [&](Rgb8 b) {
    Color3 bm = to_metric_space(b.r, b.g, b.b, space);
    Color3 hm = to_metric_space(b.r >> 1, b.g >> 1, b.b >> 1, space);
    for (size_t i = 0; i < cands.size(); ++i) {
      if (!covered[i]) {
        if (metric_dist_sq(cm[i], bm, space) < 1e-3f ||
            metric_dist_sq(cm[i], hm, space) < 1e-3f) {
          covered[i] = true;
        }
      }
    }
  };
  
  while (base_pal.size() < 32) {
    size_t idx = cands.size();
    for (size_t i = 0; i < cands.size(); ++i) {
      if (!covered[i]) { idx = i; break; }
    }
    if (idx == cands.size()) break;
    
    Rgb8 pick = cands[idx];
    if (pick.r <= 127 && pick.g <= 127 && pick.b <= 127) {
      Rgb8 dbl{
        snap_channel(std::min(255, int(pick.r) * 2), colour_bits),
        snap_channel(std::min(255, int(pick.g) * 2), colour_bits),
        snap_channel(std::min(255, int(pick.b) * 2), colour_bits)
      };
      Color3 dm = to_metric_space(dbl.r, dbl.g, dbl.b, space);
      float best_d = std::numeric_limits<float>::max();
      size_t best_j = cands.size();
      for (size_t j = 0; j < cands.size(); ++j) {
        if (!covered[j] && j != idx) {
          float d = metric_dist_sq(cm[j], dm, space);
          if (d < best_d) { best_d = d; best_j = j; }
        }
      }
      if (best_j < cands.size() && best_d < metric_dist_sq(cm[idx], dm, space)) {
        pick = cands[best_j];
      }
    }
    
    base_pal.push_back(pick);
    covered[idx] = true;
    mark_covered(pick);
  }
  
  return base_pal;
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
    if ((y & 63) == 0) cpp11::check_user_interrupt();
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
      
      size_t pal_limit = is_ham ? std::min<size_t>(eff_pal.size(), ham_levels) : eff_pal.size();
      float best_dist = std::numeric_limits<float>::max();
      int32_t best_code = 0;
      Rgb8 chosen{0, 0, 0};
      
      for (size_t i = 0; i < pal_limit; ++i) {
        float d = metric_dist_sq(target_m, pal_m[i], space);
        if (d < best_dist) {
          best_dist = d;
          best_code = static_cast<int32_t>(i);
          chosen = eff_pal[i];
        }
      }
      
      if (is_ham) {
        auto test_ham = [&](int32_t code, uint8_t cr, uint8_t cg, uint8_t cb) {
          float d = metric_dist_sq(target_m, to_metric_space(cr, cg, cb, space), space);
          if (d < best_dist) {
            best_dist = d;
            best_code = code;
            chosen = {cr, cg, cb};
          }
        };
        
        int vb = (depth == 8) ? std::clamp((int(tb) + 2) >> 2, 0, 63) : std::clamp((int(tb) + 8) / 17, 0, 15);
        int vr = (depth == 8) ? std::clamp((int(tr) + 2) >> 2, 0, 63) : std::clamp((int(tr) + 8) / 17, 0, 15);
        int vg = (depth == 8) ? std::clamp((int(tg) + 2) >> 2, 0, 63) : std::clamp((int(tg) + 8) / 17, 0, 15);
        
        uint8_t qb = (depth == 8) ? static_cast<uint8_t>((vb << 2) | (vb >> 4)) : static_cast<uint8_t>(vb * 0x11);
        uint8_t qr = (depth == 8) ? static_cast<uint8_t>((vr << 2) | (vr >> 4)) : static_cast<uint8_t>(vr * 0x11);
        uint8_t qg = (depth == 8) ? static_cast<uint8_t>((vg << 2) | (vg >> 4)) : static_cast<uint8_t>(vg * 0x11);
        
        test_ham((1 << ham_shift) | vb, prev.r, prev.g, qb);
        test_ham((2 << ham_shift) | vr, qr, prev.g, prev.b);
        test_ham((3 << ham_shift) | vg, prev.r, qg, prev.b);
        prev = chosen;
      }
      
      out[pos] = best_code;
      
      // 3. Diffuse clamped quantisation error to forward neighbors (serpentine) <--- UPDATED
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

std::vector<Rgb8> run_kmeans_hist(const std::unordered_map<uint32_t, uint32_t>& h,
                                  int k, int bits, ColorSpace sp, float wp) {
  std::vector<std::pair<uint32_t, uint32_t>> h_items(h.begin(), h.end());
  std::sort(h_items.begin(), h_items.end(),
            [](const auto& a, const auto& b) { return a.first < b.first; });
  std::vector<Rgb8> u;
  std::vector<double> wv;
  u.reserve(h_items.size());
  wv.reserve(h_items.size());
  for (const auto& kv : h_items) {
    u.push_back({uint8_t(kv.first >> 16), uint8_t(kv.first >> 8), uint8_t(kv.first)});
    wv.push_back(wp > 0.0f ? std::pow(double(kv.second), wp) : 1.0);
  }
  auto pal = seed_ham_centers(u, wv, std::min<int>(k, u.size()), sp);
  refine_ham_centers(pal, u, wv, bits, sp);
  return pal;
}

std::vector<Rgb8> quantise_kmeans_palette(const uint32_t* px, size_t n, int k,
                                          int bits, ColorSpace sp, float wp) {
  if (k <= 0 || n == 0) return {};
  std::unordered_map<uint32_t, uint32_t> counts;
  for (size_t i = 0; i < n; ++i) {
    uint8_t r = snap_channel((px[i] >> 16) & 0xFF, bits);
    uint8_t g = snap_channel((px[i] >> 8) & 0xFF, bits);
    uint8_t b = snap_channel(px[i] & 0xFF, bits);
    counts[(uint32_t(r) << 16) | (uint32_t(g) << 8) | b]++;
  }
  if (counts.empty()) return {};
  return run_kmeans_hist(counts, k, bits, sp, wp);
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
SEXP cpp_quantise_palette(cpp11::integers pixels, int n_colours, int colour_bits = 12,
                          std::string quantiser = "median-cut", std::string metric = "lab", float weight_power = 0.0f) {
  auto space = amigasuite::parse_color_space(metric);
  const auto* ptr = reinterpret_cast<const uint32_t*>(INTEGER(pixels));
  auto pal = (quantiser == "kmeans")
    ? amigasuite::quantise_kmeans_palette(ptr, pixels.size(), n_colours, colour_bits, space, weight_power)
      : amigasuite::quantise_palette(ptr, pixels.size(), n_colours, colour_bits, space, weight_power);
  cpp11::writable::strings out(pal.size());
  char hex[8];
  for (size_t i = 0; i < pal.size(); ++i) {
    std::snprintf(hex, sizeof(hex), "#%02X%02X%02X", pal[i].r, pal[i].g, pal[i].b);
    out[i] = hex;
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
    int colour_bits = 12,
    std::string quantiser = "auto",
    std::string metric = "lab",
    float weight_power = 0.25f) {
  
  int height = rgb_mat.nrow();
  int width  = rgb_mat.ncol();
  const uint32_t* px_ptr = reinterpret_cast<const uint32_t*>(INTEGER(rgb_mat));
  size_t total = static_cast<size_t>(width) * height;
  
  amigasuite::ColorSpace space = amigasuite::parse_color_space(metric);
  if (mode == "ham6") { depth = 6; colour_bits = 12; }
  else if (mode == "ham8") { depth = 8; colour_bits = 24; }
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
          amigasuite::snap_channel(r, colour_bits),
          amigasuite::snap_channel(g, colour_bits),
          amigasuite::snap_channel(b, colour_bits)
        });
      }
    } else if (mode == "ehb" && (quantiser == "auto" || quantiser == "median-cut")) {
      pal = amigasuite::quantise_ehb_palette(px_ptr, total, colour_bits, space, weight_power);
    } else {
      int n_colours = (mode == "ehb") ? 32 : ((mode == "ham6") ? 16 : ((mode == "ham8") ? 64 : (1 << depth)));
      std::string q_mode = (quantiser == "auto")
        ? ((mode == "ham6" || mode == "ham8") ? "ham-kmeans" : "median-cut")
        : quantiser;
      if (q_mode == "ham-kmeans") {
        pal = amigasuite::quantise_ham_palette(px_ptr, width, height, n_colours, colour_bits, space);
      } else if (q_mode == "kmeans") {
        pal = amigasuite::quantise_kmeans_palette(px_ptr, total, n_colours, colour_bits, space, weight_power);
      } else {
        pal = amigasuite::quantise_palette(px_ptr, total, n_colours, colour_bits, space, weight_power);
      }
    }
  }
  
  auto idx_vec = amigasuite::encode_bitmap_pixels(
    px_ptr, width, height, mode, depth, pal, dither, space);
  
  cpp11::writable::integers_matrix<> mat(height, width);
  std::memcpy(INTEGER(mat), idx_vec.data(), total * sizeof(int32_t));
  
  using namespace cpp11::literals;
  if (pal.empty()) {
    return cpp11::as_sexp(cpp11::writable::list({
      "data"_nm    = mat,
      "palette"_nm = R_NilValue
    }));
  }

  cpp11::writable::strings pal_out(pal.size());
  char buf[8];
  for (size_t i = 0; i < pal.size(); ++i) {
    std::snprintf(buf, sizeof(buf), "#%02X%02X%02X", pal[i].r, pal[i].g, pal[i].b);
    pal_out[i] = buf;
  }
  return cpp11::as_sexp(cpp11::writable::list({
    "data"_nm    = mat,
    "palette"_nm = pal_out
  }));
}

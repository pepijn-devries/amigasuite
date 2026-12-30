#pragma once

#include <cpp11.hpp>
#include <string>
#include <vector>

namespace amigasuite {

struct Rgb8 {
  uint8_t r, g, b;
};

struct Color3 {
  float c0, c1, c2;
};

enum class ColorSpace {
  LAB, SQRT_RGB, RGB
};

ColorSpace parse_color_space(const std::string& metric);
Color3 to_metric_space(uint8_t r, uint8_t g, uint8_t b, ColorSpace space);
float metric_dist_sq(const Color3& a, const Color3& b, ColorSpace space);

std::vector<Rgb8> quantise_palette(
    const uint32_t* rgb_pixels, size_t n_pixels,
    int n_colours, int colour_bits, ColorSpace space, float weight_power);

struct EncodedBitmapResult {
  std::vector<int32_t> indices;   // column-major [height * width]
  std::vector<Rgb8> base_palette; // CMAP palette (empty for "direct")
};

EncodedBitmapResult encode_bitmap_pixels(
    const uint32_t* rgb_mat, int width, int height,
    int depth, const std::string& mode,
    const std::vector<Rgb8>& user_palette,
    const std::string& dither, int colour_bits,
    ColorSpace space, float weight_power);

cpp11::writable::integers_matrix<> decode_planar(
    cpp11::raws data, int width, int height, int depth,
    std::string layout, int plane_pick, int plane_on_off);

cpp11::writable::raws encode_planar(
    cpp11::integers_matrix<> mat, int depth,
    std::string layout, int plane_pick);

} // namespace amigasuite

#pragma once

#include <cpp11.hpp>
#include <string>

namespace amigasuite {

cpp11::writable::integers_matrix<> decode_planar(
    cpp11::raws data, int width, int height, int depth,
    std::string layout, int plane_pick, int plane_on_off);

cpp11::writable::raws encode_planar(
    cpp11::integers_matrix<> mat, int depth,
    std::string layout, int plane_pick);

} // namespace amigasuite

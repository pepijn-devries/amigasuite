#include <cpp11.hpp>
#include <limits>
#include <amigasuite/codec.hpp>
#include <amigasuite/amiga_bitmap.hpp>

using namespace cpp11;

namespace {

// Helper to extract the first element of a STRSXP or factor as std::string
std::string first_string(SEXP s) {
  if (Rf_isFactor(s)) {
    SEXP lvls = Rf_getAttrib(s, R_LevelsSymbol);
    int idx = Rf_asInteger(s);
    if (lvls != R_NilValue && idx >= 1 && idx <= Rf_length(lvls)) {
      return std::string(CHAR(STRING_ELT(lvls, idx - 1)));
    }
    return "";
  }
  if (TYPEOF(s) == STRSXP && Rf_length(s) > 0) {
    return std::string(CHAR(STRING_ELT(s, 0)));
  }
  return "";
}

int raw_to_int(SEXP s, int fallback = 0) {
  if (s == R_NilValue) return fallback;
  if (Rf_isNumeric(s) && Rf_length(s) > 0) return Rf_asInteger(s);
  if (TYPEOF(s) == STRSXP && Rf_length(s) > 0) {
    return std::stoi(std::string(CHAR(STRING_ELT(s, 0))));
  }
  if (TYPEOF(s) == RAWSXP) {
    amigasuite::ByteView v{reinterpret_cast<const uint8_t*>(RAW(s)), static_cast<size_t>(Rf_xlength(s))};
    if (v.size == 1) return amigasuite::Codec::decode_u8(v, 0, 1)[0];
    if (v.size == 2) return amigasuite::Codec::decode_u16(v, 0, 2)[0];
    if (v.size == 4) return static_cast<int>(amigasuite::Codec::decode_u32(v, 0, 4)[0]);
  }
  return fallback;
}

SEXP get_list_element(SEXP list, const char* name) {
  if (list == R_NilValue || TYPEOF(list) != VECSXP) return R_NilValue;
  SEXP names = Rf_getAttrib(list, R_NamesSymbol);
  if (names == R_NilValue) return R_NilValue;
  R_xlen_t n = Rf_xlength(list);
  for (R_xlen_t i = 0; i < n; ++i) {
    if (std::strcmp(CHAR(STRING_ELT(names, i)), name) == 0) {
      return VECTOR_ELT(list, i);
    }
  }
  return R_NilValue;
}

struct IlbmSpec {
  int w;
  int h;
  int planes;
  int masking;
  int compression;
  double aspect;
  std::string mode;
  std::vector<std::string> palette;
};

SEXP unwrap_raw(SEXP obj) {
  while (obj != R_NilValue && TYPEOF(obj) == VECSXP) {
    R_xlen_t n = Rf_xlength(obj);
    if (n == 0) return R_NilValue;
    // Take the last (most locally nested / most recent) element
    obj = VECTOR_ELT(obj, n - 1);
  }
  return (obj != R_NilValue && TYPEOF(obj) == RAWSXP) ? obj : R_NilValue;
}

std::vector<SEXP> collect_raw_slices(SEXP obj) {
  std::vector<SEXP> out;
  if (obj == R_NilValue) return out;
  if (TYPEOF(obj) == RAWSXP) {
    out.push_back(obj);
  } else if (TYPEOF(obj) == VECSXP) {
    R_xlen_t n = Rf_xlength(obj);
    for (R_xlen_t i = 0; i < n; ++i) {
      SEXP el = VECTOR_ELT(obj, i);
      if (TYPEOF(el) == RAWSXP) out.push_back(el);
    }
  }
  return out;
}

IlbmSpec parse_ilbm_context(SEXP fields, double default_aspect) {
  SEXP bmhd = unwrap_raw(get_list_element(fields, "BMHD"));
  if (bmhd == R_NilValue || TYPEOF(bmhd) != RAWSXP || Rf_xlength(bmhd) < 16) {
    throw std::invalid_argument("Valid BMHD chunk required in context$fields for ILBM BODY");
  }
  amigasuite::ByteView bv{
    reinterpret_cast<const uint8_t*>(RAW(bmhd)),
    static_cast<size_t>(Rf_xlength(bmhd))
  };
  auto wh    = amigasuite::Codec::decode_u16(bv, 0, 4);
  auto flags = amigasuite::Codec::decode_u8(bv, 8, 8); // [0]=nPlanes,[1]=masking,[2]=comp,[6]=xAsp,[7]=yAsp
  double asp = (flags[6] > 0 && flags[7] > 0)
    ? static_cast<double>(flags[7]) / static_cast<double>(flags[6])
    : default_aspect;
  
  uint32_t camg_val = 0;
  SEXP camg = unwrap_raw(get_list_element(fields, "CAMG"));
  if (camg != R_NilValue && TYPEOF(camg) == RAWSXP && Rf_xlength(camg) >= 4) {
    amigasuite::ByteView cv{reinterpret_cast<const uint8_t*>(RAW(camg)), 4};
    camg_val = static_cast<uint32_t>(amigasuite::Codec::decode_u32(cv, 0, 4)[0]);
  }
  
  std::string mode = "indexed";
  if ((camg_val & 0x0800u) && (flags[0] == 6 || flags[0] == 8)) {
    mode = (flags[0] == 8) ? "ham8" : "ham6";
  } else if ((camg_val & 0x0080u) && flags[0] == 6) {
    mode = "ehb";
  } else if (flags[0] == 24) {
    mode = "direct";
  }
  
  std::vector<std::string> pal;
  SEXP cmap = unwrap_raw(get_list_element(fields, "CMAP"));
  if (cmap != R_NilValue && TYPEOF(cmap) == RAWSXP && Rf_xlength(cmap) >= 3) {
    amigasuite::ByteView pv{
      reinterpret_cast<const uint8_t*>(RAW(cmap)),
      static_cast<size_t>(Rf_xlength(cmap))
    };
    pal = amigasuite::Codec::decode_rgb24(pv, 0, pv.size);
    if (mode == "ehb") {
      pal = amigasuite::Codec::expand_ehb_palette(pal);
    }
  }
  
  return IlbmSpec{wh[0], wh[1], flags[0], flags[1], flags[2], asp, mode, std::move(pal)};
}

SEXP make_bitmap_obj(const std::vector<uint8_t>& planar, const IlbmSpec& info) {
  int n_planes = info.planes + (info.masking == 1 ? 1 : 0);
  writable::raws raw_buf(planar.size());
  if (!planar.empty()) {
    std::memcpy(RAW(raw_buf), planar.data(), planar.size());
  }
  
  int pick = (info.masking == 1 && info.planes < 31)
    ? ((1 << info.planes) - 1)
    : 0;
  
  SEXP grid = PROTECT(cpp11::as_sexp(amigasuite::decode_planar(
    raw_buf, info.w, info.h, n_planes, "interleaved", pick, 0)));
  
  SEXP pal_out = R_NilValue;
  if (!info.palette.empty()) {
    writable::strings tmp(info.palette.size());
    for (size_t i = 0; i < info.palette.size(); ++i) {
      tmp[i] = info.palette[i];
    }
    pal_out = tmp;
  }
  PROTECT(pal_out);
  
  cpp11::function ctor = cpp11::package("amigasuite")["new_amiga_bitmap"];
  SEXP bmp = PROTECT(ctor(
    grid,
    cpp11::named_arg("depth")        = info.planes,
    cpp11::named_arg("mode")         = info.mode,
    cpp11::named_arg("palette")      = pal_out,
    cpp11::named_arg("pixel_aspect") = info.aspect,
    cpp11::named_arg("compression")  = info.compression
  ));
  
  UNPROTECT(3);
  return bmp;
}

struct AmigaImageHeader {
  int width;
  int height;
  int depth;
  int plane_pick;
  int plane_on_off;
};

AmigaImageHeader parse_image_header_from_context(SEXP context, size_t byte_len) {
  if (context == R_NilValue || TYPEOF(context) != VECSXP)
    throw std::invalid_argument("context list required for amiga_bitmap");
  
  // 1. Direct width/depth options in context (e.g., PointerMatrix, amiga_hw_sprite)
  SEXP w_opt = get_list_element(context, "width");
  SEXP d_opt = get_list_element(context, "depth");
  if (w_opt != R_NilValue && d_opt != R_NilValue) {
    int w = raw_to_int(w_opt), d = raw_to_int(d_opt);
    SEXP h_opt = get_list_element(context, "height");
    int stride = ((w + 15) / 16) * 2 * d;
    int h = (h_opt != R_NilValue) ? raw_to_int(h_opt) : (stride > 0 ? static_cast<int>(byte_len / stride) : 0);
    return AmigaImageHeader{w, h, d, 0, 0};
  }
  
  SEXP fields = get_list_element(context, "fields");
  if (fields == R_NilValue || TYPEOF(fields) != VECSXP || Rf_xlength(fields) == 0)
    throw std::invalid_argument("context$fields or width/depth required");
  
  // 2a. Named scalar fields in context$fields (e.g., AmigaBASIC Width/Height/Depth)
  SEXP fw = get_list_element(fields, "Width");
  SEXP fh = get_list_element(fields, "Height");
  SEXP fd = get_list_element(fields, "Depth");
  if (fw != R_NilValue && fh != R_NilValue && fd != R_NilValue) {
    return AmigaImageHeader{
      raw_to_int(fw), raw_to_int(fh), raw_to_int(fd),
      raw_to_int(get_list_element(fields, "PlanePick")),
      raw_to_int(get_list_element(fields, "PlaneOnOff"))
    };
  }

  // 2b. Amiga TextFont strike fields in context$fields (tf_Modulo * 8 wide, tf_YSize tall, depth 1)
  SEXP fmod = get_list_element(fields, "tf_Modulo");
  SEXP fys  = get_list_element(fields, "tf_YSize");
  if (fmod != R_NilValue && fys != R_NilValue) {
    int depth = (d_opt != R_NilValue) ? raw_to_int(d_opt) : 1;
    return AmigaImageHeader{
      raw_to_int(fmod) * 8,
      raw_to_int(fys),
      depth,
      0,
      0
    };
  }
  
  // 3. Single struct header in context$fields[[1]] (20-byte struct Image or decoded list)
  SEXP hdr = VECTOR_ELT(fields, 0);
  if (TYPEOF(hdr) == RAWSXP && Rf_xlength(hdr) >= 16) {
    amigasuite::ByteView v{reinterpret_cast<const uint8_t*>(RAW(hdr)), static_cast<size_t>(Rf_xlength(hdr))};
    auto dims = amigasuite::Codec::decode_i16(v, 4, 6);
    auto masks = amigasuite::Codec::decode_u8(v, 14, 2);
    return AmigaImageHeader{dims[0], dims[1], dims[2], masks[0], masks[1]};
  }
  if (TYPEOF(hdr) == VECSXP) {
    return AmigaImageHeader{
      raw_to_int(get_list_element(hdr, "Width")),
      raw_to_int(get_list_element(hdr, "Height")),
      raw_to_int(get_list_element(hdr, "Depth")),
      raw_to_int(get_list_element(hdr, "PlanePick")),
      raw_to_int(get_list_element(hdr, "PlaneOnOff"))
    };
  }
  throw std::invalid_argument("Unsupported image header in context$fields");
}

double pixel_aspect_from_context(SEXP context) {
  SEXP pa = get_list_element(context, "pixel_aspect");
  if (pa == R_NilValue) {
    SEXP opts = get_list_element(context, "options");
    if (opts != R_NilValue) pa = get_list_element(opts, "pixel_aspect");
  }
  if (pa != R_NilValue) {
    if (Rf_isNumeric(pa) && Rf_length(pa) > 0) {
      return Rf_asReal(pa);
    }
    if (TYPEOF(pa) == STRSXP && Rf_length(pa) > 0) {
      return std::stod(std::string(CHAR(STRING_ELT(pa, 0))));
    }
  }
  return 1.0;
}

std::string layout_from_context(SEXP context) {
  SEXP lay = get_list_element(context, "layout");
  if (lay == R_NilValue) {
    SEXP opts = get_list_element(context, "options");
    if (opts != R_NilValue) lay = get_list_element(opts, "layout");
  }
  if (lay != R_NilValue && TYPEOF(lay) == STRSXP && Rf_length(lay) > 0) {
    return std::string(CHAR(STRING_ELT(lay, 0)));
  }
  return "sequential";
}

amigasuite::BasicTokenTable unpack_token_table(SEXP lookup_codes,
                                               SEXP lookup_words) {
  if (lookup_codes == R_NilValue || lookup_words == R_NilValue) {
    throw std::invalid_argument(
        "lookup_codes and lookup_words are required for 'amiga_basic_tokens'");
  }
  if (!Rf_isNumeric(lookup_codes) || TYPEOF(lookup_words) != STRSXP) {
    throw std::invalid_argument(
        "lookup_codes must be numeric and lookup_words must be character");
  }
  R_xlen_t n_codes = Rf_xlength(lookup_codes);
  R_xlen_t n_words = Rf_xlength(lookup_words);
  if (n_codes != n_words) {
    throw std::invalid_argument(
        "lookup_codes and lookup_words must have the same length");
  }
  
  cpp11::doubles num_codes = cpp11::as_doubles(lookup_codes);
  std::vector<uint32_t> codes;
  std::vector<std::string> words;
  codes.reserve(static_cast<size_t>(n_codes));
  words.reserve(static_cast<size_t>(n_words));
  
  for (R_xlen_t i = 0; i < n_codes; ++i) {
    if (std::isnan(num_codes[i])) {
      throw std::invalid_argument("lookup_codes cannot contain NA");
    }
    codes.push_back(static_cast<uint32_t>(std::llround(num_codes[i])));
    words.emplace_back(CHAR(STRING_ELT(lookup_words, i)));
  }
  return amigasuite::BasicTokenTable::from_lookup(codes, words);
}

amigasuite::BasicTokenTable token_table_from_context(SEXP context) {
  SEXP df = get_list_element(context, "lookup");
  if (df == R_NilValue || TYPEOF(df) != VECSXP) {
    throw std::invalid_argument("context$lookup data.frame is required");
  }
  SEXP codes_sexp = get_list_element(df, "lookup_value");
  SEXP words_sexp = get_list_element(df, "result");
  return unpack_token_table(codes_sexp, words_sexp);
}

std::vector<std::string> unpack_symbol_table(SEXP symbol_table) {
  if (symbol_table == R_NilValue) {
    return {};
  }
  if (TYPEOF(symbol_table) == RAWSXP) {
    return amigasuite::parse_basic_symbols(
      reinterpret_cast<const uint8_t*>(RAW(symbol_table)),
      static_cast<size_t>(Rf_xlength(symbol_table)));
  }
  if (TYPEOF(symbol_table) == STRSXP) {
    R_xlen_t n = Rf_xlength(symbol_table);
    std::vector<std::string> symbols;
    symbols.reserve(static_cast<size_t>(n));
    for (R_xlen_t i = 0; i < n; ++i) {
      symbols.emplace_back(CHAR(STRING_ELT(symbol_table, i)));
    }
    return symbols;
  }
  throw std::invalid_argument(
      "symbol_table must be raw, character, or NULL");
}

std::vector<std::string> symbols_from_context(SEXP context) {
  SEXP fields = get_list_element(context, "fields");
  SEXP sym_sexp = get_list_element(fields, "SymbolTable");
  return unpack_symbol_table(sym_sexp);
}

// Helper: attaches round-trip metadata attributes to any decoded R SEXP
SEXP attach_amiga_attrs(SEXP obj, const std::string& amiga_type, size_t byte_len, bool is_variable) {
  Rf_setAttrib(obj, Rf_install("amiga_type"), Rf_mkString(amiga_type.c_str()));
  Rf_setAttrib(obj, Rf_install("byte_length"),
               is_variable ? Rf_ScalarReal(NA_REAL) : Rf_ScalarReal(static_cast<double>(byte_len)));
  
  // Insert "amiga_val" at position 2 (index 1) if existing classes are present
  SEXP old_cls = Rf_getAttrib(obj, R_ClassSymbol);
  if (old_cls == R_NilValue || Rf_length(old_cls) == 0) {
    Rf_setAttrib(obj, R_ClassSymbol, Rf_mkString("amiga_val"));
  } else {
    int n = Rf_length(old_cls);
    SEXP new_cls = PROTECT(Rf_allocVector(STRSXP, n + 1));
    SET_STRING_ELT(new_cls, 0, STRING_ELT(old_cls, 0));
    SET_STRING_ELT(new_cls, 1, Rf_mkChar("amiga_val"));
    for (int i = 1; i < n; ++i) SET_STRING_ELT(new_cls, i + 1, STRING_ELT(old_cls, i));
    Rf_setAttrib(obj, R_ClassSymbol, new_cls);
    UNPROTECT(1);
  }
  return obj;
}

cpp11::raws to_cpp11_raws(const std::vector<uint8_t>& bytes) {
  writable::raws out(bytes.size());
  if (!bytes.empty()) {
    std::memcpy(RAW(out), bytes.data(), bytes.size());
  }
  return out;
}

template <typename T>
T check_bounds(int64_t v, int64_t lo, int64_t hi, const char* type_name) {
  if (v < lo || v > hi) {
    throw std::out_of_range(std::string("Value ") + std::to_string(v) +
                            " out of range for " + type_name);
  }
  return static_cast<T>(v);
}

} // namespace

[[cpp11::register]]
SEXP cpp_decode_chunk(cpp11::raws raw_vec,
                      double offset,
                      double byte_length,
                      std::string var_interpreter,
                      bool is_variable_length = false,
                      SEXP context = R_NilValue) {
  amigasuite::ByteView view{
    reinterpret_cast<const uint8_t*>(RAW(raw_vec)),
    static_cast<size_t>(raw_vec.size())
  };
  size_t off = static_cast<size_t>(offset);
  size_t len = static_cast<size_t>(byte_length);
  
  if (var_interpreter == "int8") {
    auto v = amigasuite::Codec::decode_i8(view, off, len);
    writable::integers out(v.begin(), v.end());
    return attach_amiga_attrs(out, var_interpreter, len, is_variable_length);
  }
  if (var_interpreter == "uint8") {
    auto v = amigasuite::Codec::decode_u8(view, off, len);
    writable::integers out(v.begin(), v.end());
    return attach_amiga_attrs(out, var_interpreter, len, is_variable_length);
  }
  if (var_interpreter == "uint8_null") {
    size_t n_elems = (len > 0 && off + len <= view.size && view.data[off + len - 1] == 0x00)
    ? (len - 1)
      : len;
    auto v = amigasuite::Codec::decode_u8(view, off, n_elems);
    writable::integers out(v.begin(), v.end());
    return attach_amiga_attrs(out, var_interpreter, len, is_variable_length);
  }
  if (var_interpreter == "int16") {
    auto v = amigasuite::Codec::decode_i16(view, off, len);
    writable::integers out(v.begin(), v.end());
    return attach_amiga_attrs(out, var_interpreter, len, is_variable_length);
  }
  if (var_interpreter == "uint16") {
    auto v = amigasuite::Codec::decode_u16(view, off, len);
    writable::integers out(v.begin(), v.end());
    return attach_amiga_attrs(out, var_interpreter, len, is_variable_length);
  }
  if (var_interpreter == "int32") {
    auto v = amigasuite::Codec::decode_i32(view, off, len);
    writable::integers out(v.begin(), v.end());
    return attach_amiga_attrs(out, var_interpreter, len, is_variable_length);
  }
  if (var_interpreter == "uint32") {
    auto v = amigasuite::Codec::decode_u32(view, off, len);
    writable::doubles out(v.begin(), v.end());
    return attach_amiga_attrs(out, var_interpreter, len, is_variable_length);
  }
  if (var_interpreter == "string_ascii") {
    std::string s = amigasuite::Codec::decode_string_ascii(view, off, len);
    writable::strings out({s});
    return attach_amiga_attrs(out, var_interpreter, len, is_variable_length);
  }
  if (var_interpreter == "string_null") {
    std::string s = amigasuite::Codec::decode_string_null(view, off, len);
    writable::strings out({s});
    return attach_amiga_attrs(out, var_interpreter, len, is_variable_length);
  }
  if (var_interpreter == "string_nullpadded") {
    std::string s = amigasuite::Codec::decode_string_nullpadded(view, off, len);
    writable::strings out({s});
    return attach_amiga_attrs(out, var_interpreter, len, is_variable_length);
  }
  if (var_interpreter == "string_pascal") {
    auto syms = amigasuite::Codec::decode_string_pascal(view, off, len);
    writable::strings out(syms.size());
    for (size_t i = 0; i < syms.size(); ++i) {
      out[i] = syms[i];
    }
    return attach_amiga_attrs(out, var_interpreter, len, is_variable_length);
  }
  if (var_interpreter == "amiga_timeval") {
    double secs = amigasuite::Codec::decode_timeval(view, off, len);
    writable::doubles out({secs});
    return attach_amiga_attrs(out, var_interpreter, len, is_variable_length);
  }
  if (var_interpreter == "palette0") {
    auto hex = amigasuite::Codec::decode_palette0(view, off, len);
    writable::strings out(hex.begin(), hex.end());
    return attach_amiga_attrs(out, var_interpreter, len, is_variable_length);
  }
  if (var_interpreter == "rgb24") {
    auto hex = amigasuite::Codec::decode_rgb24(view, off, len);
    writable::strings out(hex.begin(), hex.end());
    return attach_amiga_attrs(out, var_interpreter, len, is_variable_length);
  }
  if (var_interpreter == "amiga_basic_tokens") {
    if (off + len > view.size) {
      throw std::out_of_range("Raw slice exceeds file size");
    }
    auto table = token_table_from_context(context);
    auto symbols = symbols_from_context(context);
    std::string line = amigasuite::decode_amiga_basic_tokens(
      view.data + off, len, table, symbols);
    writable::strings out(1);
    out[0] = line;
    return attach_amiga_attrs(out, var_interpreter, len, is_variable_length);
  }
  if (var_interpreter == "amiga_basic_protected") {
    if (off + len > view.size) {
      throw std::out_of_range("Raw slice exceeds file size");
    }
    auto plain = amigasuite::Codec::crypt_amiga_basic(view.data + off, len, true);
    writable::raws bas_raw(plain.size() + 1);
    RAW(bas_raw)[0] = 0xF5;
    if (!plain.empty()) {
      std::memcpy(RAW(bas_raw) + 1, plain.data(), plain.size());
    }
    cpp11::function ctor = cpp11::package("amigasuite")["new_amiga_raw"];
    return ctor(bas_raw, cpp11::named_arg("file_type") = "amiga-basic");
  }
  if (var_interpreter == "amiga_bitmap") {
    if (off + len > view.size) {
      throw std::out_of_range("Raw slice exceeds file size");
    }
    AmigaImageHeader hdr = parse_image_header_from_context(context, len);
    std::string layout  = layout_from_context(context);
    double pixel_aspect = pixel_aspect_from_context(context);
    
    writable::raws slice(len);
    if (len > 0) std::memcpy(RAW(slice), view.data + off, len);
    
    SEXP mat = PROTECT(cpp11::as_sexp(amigasuite::decode_planar(
      slice, hdr.width, hdr.height, hdr.depth, layout,
      hdr.plane_pick, hdr.plane_on_off)));
    
    cpp11::function new_bitmap = cpp11::package("amigasuite")["new_amiga_bitmap"];
    SEXP bmp = PROTECT(new_bitmap(
      mat,
      cpp11::named_arg("depth")        = hdr.depth,
      cpp11::named_arg("mode")         = "indexed",
      cpp11::named_arg("pixel_aspect") = pixel_aspect,
      cpp11::named_arg("plane_pick")   = hdr.plane_pick,
      cpp11::named_arg("plane_on_off") = hdr.plane_on_off
    ));
    SEXP res = attach_amiga_attrs(bmp, var_interpreter, len, is_variable_length);
    UNPROTECT(2);
    return res;
  }
  if (var_interpreter == "iff_body") {
    SEXP fields = get_list_element(context, "fields");
    SEXP ft = unwrap_raw(get_list_element(fields, "FormType"));
    if (ft == R_NilValue) {
      throw std::invalid_argument("Valid FormType required in context$fields for iff_body");
    }
    std::string form(reinterpret_cast<const char*>(RAW(ft)), Rf_xlength(ft));
    if (form == "ILBM") {
      auto spec = parse_ilbm_context(fields, pixel_aspect_from_context(context));
      int stride_planes = spec.planes + (spec.masking == 1 ? 1 : 0);
      size_t row_bytes = ((spec.w + 15) / 16) * 2 * stride_planes;
      auto unpacked = (spec.compression == 1)
        ? amigasuite::Codec::decompress_byterun1(view, off, len, row_bytes * spec.h)
          : std::vector<uint8_t>(view.data + off, view.data + off + len);
      
      // Wrap the unpacked bytes in a cpp11::raws vector for decode_planar
      writable::raws slice(unpacked.size());
      if (!unpacked.empty()) {
        std::memcpy(RAW(slice), unpacked.data(), unpacked.size());
      }
      
      // If a stencil mask plane is interleaved (masking == 1), skip it by setting plane_pick
      int plane_pick = (spec.masking == 1 && spec.planes < 31)
        ? ((1 << spec.planes) - 1)
        : 0;
      
      SEXP mat = PROTECT(cpp11::as_sexp(amigasuite::decode_planar(
        slice, spec.w, spec.h, stride_planes, "interleaved", plane_pick, 0)));
      
      // Convert std::vector<std::string> palette to R character vector (or R_NilValue)
      SEXP pal_sexp = R_NilValue;
      if (!spec.palette.empty()) {
        writable::strings pal_vec(spec.palette.size());
        for (size_t i = 0; i < spec.palette.size(); ++i) {
          pal_vec[i] = spec.palette[i];
        }
        pal_sexp = pal_vec;
      }
      PROTECT(pal_sexp);
      
      cpp11::function new_bitmap = cpp11::package("amigasuite")["new_amiga_bitmap"];
      SEXP bmp = PROTECT(new_bitmap(
        mat,
        cpp11::named_arg("depth")        = spec.planes,
        cpp11::named_arg("mode")         = spec.mode,
        cpp11::named_arg("palette")      = pal_sexp,
        cpp11::named_arg("pixel_aspect") = spec.aspect,
        cpp11::named_arg("compression")  = spec.compression
      ));
      
      // Tag with "amiga_bitmap" so cpp_encode_chunk() can re-encode it directly
      SEXP res = attach_amiga_attrs(bmp, "amiga_bitmap", len, is_variable_length);
      UNPROTECT(3);
      return res;
    }
    if (form == "8SVX" || form == "16SV") {
      int bit_depth = (form == "16SV") ? 16 : 8;
      cpp11::writable::list smp_ctx;
      smp_ctx.push_back(cpp11::named_arg("bits") = bit_depth);
      
      SEXP vhdr_s = unwrap_raw(get_list_element(fields, "VHDR"));
      if (vhdr_s != R_NilValue && TYPEOF(vhdr_s) == RAWSXP && Rf_xlength(vhdr_s) >= 20) {
        amigasuite::ByteView vhdr{
          reinterpret_cast<const uint8_t*>(RAW(vhdr_s)),
          static_cast<size_t>(Rf_xlength(vhdr_s))
        };
        smp_ctx.push_back(cpp11::named_arg("OneShotHiSamples") = static_cast<int>(vhdr.read_u32_be(0)));
        smp_ctx.push_back(cpp11::named_arg("RepeatHiSamples")  = static_cast<int>(vhdr.read_u32_be(4)));
        smp_ctx.push_back(cpp11::named_arg("SamplesPerSec")    = static_cast<double>(vhdr.read_u16_be(12)));
        smp_ctx.push_back(cpp11::named_arg("SCompression")     = static_cast<int>(vhdr.read_u8(15)));
        smp_ctx.push_back(cpp11::named_arg("Volume")           = static_cast<double>(vhdr.read_u32_be(16)));
      }
      
      SEXP chan_s = unwrap_raw(get_list_element(fields, "CHAN"));
      if (chan_s != R_NilValue && TYPEOF(chan_s) == RAWSXP && Rf_xlength(chan_s) >= 4) {
        amigasuite::ByteView chan{
          reinterpret_cast<const uint8_t*>(RAW(chan_s)),
          static_cast<size_t>(Rf_xlength(chan_s))
        };
        smp_ctx.push_back(cpp11::named_arg("Channel") = static_cast<int>(chan.read_u32_be(0)));
      }
      
      return cpp_decode_chunk(raw_vec, offset, byte_length, "amiga_sample", is_variable_length, smp_ctx);
    }
    
  }
  if (var_interpreter == "anim_dlta") {
    SEXP fld = get_list_element(context, "fields");
    auto cfg = parse_ilbm_context(fld, pixel_aspect_from_context(context));
    SEXP b0 = unwrap_raw(get_list_element(fld, "BODY"));
    if (b0 == R_NilValue) {
      throw std::invalid_argument("Missing BODY chunk for anim_dlta");
    }
    int tot_planes = cfg.planes + (cfg.masking == 1 ? 1 : 0);
    size_t row_sz = ((cfg.w + 15) / 16) * 2 * tot_planes;
    amigasuite::ByteView bv0{reinterpret_cast<const uint8_t*>(RAW(b0)), static_cast<size_t>(Rf_xlength(b0))};
    auto base = (cfg.compression == 1)
      ? amigasuite::Codec::decompress_byterun1(bv0, 0, bv0.size, row_sz * cfg.h)
        : std::vector<uint8_t>(bv0.data, bv0.data + bv0.size);
    
    SEXP d_sexp = get_list_element(fld, "DLTA");
    auto d_list = collect_raw_slices(d_sexp);
    auto a_list = collect_raw_slices(get_list_element(fld, "ANHD"));
    
    int target_nid = raw_to_int(get_list_element(context, "node_id"), -1);
    SEXP d_nids = (d_sexp != R_NilValue) ? Rf_getAttrib(d_sexp, Rf_install("node_ids")) : R_NilValue;
    
    std::vector<SEXP> active_d;
    for (size_t i = 0; i < d_list.size(); ++i) {
      if (target_nid > 0 && d_nids != R_NilValue && TYPEOF(d_nids) == INTSXP &&
          static_cast<R_xlen_t>(i) < Rf_xlength(d_nids)) {
        if (INTEGER(d_nids)[i] > target_nid) break;
      }
      active_d.push_back(d_list[i]);
    }
    size_t a_shift = (a_list.size() > d_list.size()) ? (a_list.size() - d_list.size()) : 0;
    std::vector<uint8_t> buf[2] = {base, base};
    size_t last_slot = 0;
    
    for (size_t k = 0; k < active_d.size(); ++k) {
      amigasuite::ByteView dv{
        reinterpret_cast<const uint8_t*>(RAW(active_d[k])),
        static_cast<size_t>(Rf_xlength(active_d[k]))
      };
      uint8_t op = 5, interleave = 0;
      uint32_t bits = 0;
      if (k + a_shift < a_list.size()) {
        amigasuite::ByteView av{
          reinterpret_cast<const uint8_t*>(RAW(a_list[k + a_shift])),
          static_cast<size_t>(Rf_xlength(a_list[k + a_shift]))
        };
        if (av.size >= 20) {
          op = av.read_u8(0);
          interleave = av.read_u8(14);
          bits = av.read_u32_be(16);
        }
      }
      if (op != 5) {
        throw std::invalid_argument("Unsupported ANIM compression op: " + std::to_string(op));
      }
      last_slot = (interleave == 1) ? 0 : (k % 2);
      amigasuite::Codec::apply_anim_op5(
        dv, buf[last_slot], cfg.w, cfg.h, cfg.planes, tot_planes, (bits & 0x02u) != 0
      );
    }
    
    SEXP bmp = PROTECT(make_bitmap_obj(buf[last_slot], cfg));
    SEXP res = attach_amiga_attrs(bmp, "amiga_bitmap", len, is_variable_length);
    UNPROTECT(1);
    return res;
  }
  if (var_interpreter == "tracker_pattern") {
    if (off + len > view.size || len % 256 != 0) {
      throw std::invalid_argument("Invalid tracker_pattern byte_length");
    }
    int n_channels = static_cast<int>(len / 256);
    int n_cells = 64 * n_channels;
    
    writable::integers row_col(n_cells);
    writable::integers chan_col(n_cells);
    writable::integers period_col(n_cells);
    writable::integers sample_col(n_cells);
    writable::strings effect_col(n_cells);
    
    char hex_buf[4];
    for (int i = 0; i < n_cells; ++i) {
      size_t p = off + static_cast<size_t>(i) * 4;
      uint8_t b0 = view.data[p];
      uint8_t b1 = view.data[p + 1];
      uint8_t b2 = view.data[p + 2];
      uint8_t b3 = view.data[p + 3];
      
      row_col[i]    = (i / n_channels) + 1;
      chan_col[i]   = (i % n_channels) + 1;
      period_col[i] = ((static_cast<int>(b0) & 0x0F) << 8) | static_cast<int>(b1);
      sample_col[i] = (static_cast<int>(b0) & 0xF0) | (static_cast<int>(b2) >> 4);
      
      uint16_t eff12 = ((static_cast<uint16_t>(b2) & 0x0F) << 8) | static_cast<uint16_t>(b3);
      std::snprintf(hex_buf, sizeof(hex_buf), "%03X", eff12);
      effect_col[i] = hex_buf;
    }
    
    cpp11::function apply_lut = cpp11::package("amigasuite")["apply_lookup"];
    SEXP note_col = PROTECT(apply_lut(
      period_col,
      cpp11::named_arg("table_name") = "ProTrackerNotes",
      cpp11::named_arg("mode") = "closest"
    ));
    
    writable::list df(6);
    df[0] = row_col;
    df[1] = chan_col;
    df[2] = note_col;
    df[3] = period_col;
    df[4] = sample_col;
    df[5] = effect_col;
    
    df.names() = {"row", "channel", "note", "period", "sample", "effect"};
    df.attr("row.names") = {NA_INTEGER, -n_cells};
    df.attr("class") = {"data.frame"};
    
    SEXP res = attach_amiga_attrs(df, var_interpreter, len, is_variable_length);
    UNPROTECT(1);
    return res;
  }
  
  if (var_interpreter == "amiga_sample") {
    if (off + len > view.size) {
      throw std::out_of_range("amiga_sample extends beyond buffer");
    }
    
    int bit_depth = 8;
    int n_channels = 1;
    double sample_rate = 8363.0;
    bool has_loop = false;
    int loop_start = 0;
    int loop_length = 0;
    double volume = 1.0;
    std::string comp_str = "none";
    
    if (context != R_NilValue && TYPEOF(context) == VECSXP) {
      SEXP bits_s = get_list_element(context, "bits");
      if (bits_s != R_NilValue && Rf_length(bits_s) > 0) {
        int b = Rf_asInteger(bits_s);
        if (b == 8 || b == 16) bit_depth = b;
      }
      
      // Channel layout from IFF CHAN chunk ("STEREO" or integer 6 => 2 channels)
      SEXP chan_s = get_list_element(context, "Channel");
      if (chan_s != R_NilValue && Rf_length(chan_s) > 0) {
        if (TYPEOF(chan_s) == STRSXP || Rf_isFactor(chan_s)) {
          if (first_string(chan_s) == "STEREO") n_channels = 2;
        } else if (Rf_asInteger(chan_s) == 6) {
          n_channels = 2;
        }
      }
      
      // Compression from IFF VHDR SCompression ("FIBONACCI"=1, "EXPONENTIAL"=2)
      SEXP comp_s = get_list_element(context, "SCompression");
      if (comp_s != R_NilValue && Rf_length(comp_s) > 0) {
        if (TYPEOF(comp_s) == STRSXP || Rf_isFactor(comp_s)) {
          std::string cs = first_string(comp_s);
          if (cs == "FIBONACCI") comp_str = "fibonacci";
          else if (cs == "EXPONENTIAL") comp_str = "exponential";
        } else {
          int cv = Rf_asInteger(comp_s);
          if (cv == 1) comp_str = "fibonacci";
          else if (cv == 2) comp_str = "exponential";
        }
      }
      
      // Check for tracker-module SampleInfo fields vs. IFF VHDR fields
      SEXP wls_s = get_list_element(context, "Wloopstart");
      SEXP wle_s = get_list_element(context, "Wloopend");
      SEXP ft_s  = get_list_element(context, "Finetune");
      SEXP sps_s = get_list_element(context, "SamplesPerSec");
      SEXP os_s  = get_list_element(context, "OneShotHiSamples");
      SEXP rp_s  = get_list_element(context, "RepeatHiSamples");
      SEXP vol_s = get_list_element(context, "Volume");
      
      if (wls_s != R_NilValue || wle_s != R_NilValue) {
        int wls = (wls_s != R_NilValue && Rf_length(wls_s) > 0) ? Rf_asInteger(wls_s) : 0;
        int wle = (wle_s != R_NilValue && Rf_length(wle_s) > 0) ? Rf_asInteger(wle_s) : 0;
        int ft  = (ft_s  != R_NilValue && Rf_length(ft_s)  > 0) ? Rf_asInteger(ft_s)  : 0;
        loop_start  = wls * 2;
        loop_length = wle * 2;
        has_loop    = (wle > 1);
        sample_rate = 8287.0 * std::pow(2.0, static_cast<double>(ft) / 96.0);
        if (vol_s != R_NilValue && Rf_length(vol_s) > 0) {
          volume = static_cast<double>(Rf_asReal(vol_s)) / 64.0;
        }
      } else {
        if (sps_s != R_NilValue && Rf_length(sps_s) > 0) {
          double r = Rf_asReal(sps_s);
          if (r > 0.0) sample_rate = r;
        }
        int os = (os_s != R_NilValue && Rf_length(os_s) > 0) ? Rf_asInteger(os_s) : 0;
        int rp = (rp_s != R_NilValue && Rf_length(rp_s) > 0) ? Rf_asInteger(rp_s) : 0;
        loop_start  = os;
        loop_length = rp;
        has_loop    = (rp > 0);
        if (vol_s != R_NilValue && Rf_length(vol_s) > 0) {
          volume = static_cast<double>(Rf_asReal(vol_s)) / 65536.0;
        }
      }
    }
    
    // Decompress 8SVX delta-encoded stream if needed (2-byte header: pad + initial int8)
    std::vector<uint8_t> pcm_buf;
    const uint8_t* src = view.data + off;
    size_t src_len = len;
    
    if (bit_depth == 8 && (comp_str == "fibonacci" || comp_str == "exponential") && len >= 2) {
      static const int8_t fib_tbl[16] = {-34, -21, -13, -8, -5, -3, -2, -1, 0, 1, 2, 3, 5, 8, 13, 21};
      static const int8_t exp_tbl[16] = {-128, -64, -32, -16, -8, -4, -2, -1, 0, 1, 2, 4, 8, 16, 32, 64};
      const int8_t* tbl = (comp_str == "fibonacci") ? fib_tbl : exp_tbl;
      
      pcm_buf.reserve((len - 2) * 2);
      int8_t cur = static_cast<int8_t>(src[1]);
      for (size_t i = 2; i < len; ++i) {
        uint8_t b = src[i];
        cur = static_cast<int8_t>(cur + tbl[(b >> 4) & 0x0F]);
        pcm_buf.push_back(static_cast<uint8_t>(cur));
        cur = static_cast<int8_t>(cur + tbl[b & 0x0F]);
        pcm_buf.push_back(static_cast<uint8_t>(cur));
      }
      src = pcm_buf.data();
      src_len = pcm_buf.size();
    }
    
    int bytes_per_sample = bit_depth / 8;
    size_t total_samples = src_len / static_cast<size_t>(bytes_per_sample);
    size_t n_frames = total_samples / static_cast<size_t>(n_channels);
    
    writable::integers mat(static_cast<R_xlen_t>(n_frames * n_channels));
    for (int ch = 0; ch < n_channels; ++ch) {
      size_t ch_byte_off = static_cast<size_t>(ch) * n_frames * static_cast<size_t>(bytes_per_sample);
      for (size_t i = 0; i < n_frames; ++i) {
        size_t pos = ch_byte_off + i * static_cast<size_t>(bytes_per_sample);
        int32_t sample_val = 0;
        if (bit_depth == 8) {
          sample_val = static_cast<int8_t>(src[pos]);
        } else {
          uint16_t u16 = (static_cast<uint16_t>(src[pos]) << 8) | static_cast<uint16_t>(src[pos + 1]);
          sample_val = static_cast<int16_t>(u16);
        }
        mat[static_cast<R_xlen_t>(ch) * static_cast<R_xlen_t>(n_frames) + static_cast<R_xlen_t>(i)] = sample_val;
      }
    }
    mat.attr("dim") = {static_cast<int>(n_frames), n_channels};
    
    cpp11::function new_smp = cpp11::package("amigasuite")["new_amiga_sample"];
    SEXP smp_obj = PROTECT(new_smp(
      mat,
      cpp11::named_arg("sample_rate") = sample_rate,
      cpp11::named_arg("bit_depth")   = bit_depth,
      cpp11::named_arg("loop")        = has_loop,
      cpp11::named_arg("loop_start")  = loop_start,
      cpp11::named_arg("loop_length") = loop_length,
      cpp11::named_arg("volume")      = volume,
      cpp11::named_arg("compression") = comp_str
    ));
    SEXP res = attach_amiga_attrs(smp_obj, var_interpreter, len, is_variable_length);
    UNPROTECT(1);
    return res;
  }
  
  // Fallback ("raw", "guess", or custom unimplemented types): return untouched raw slice
  if (off + len > view.size) throw std::out_of_range("Raw slice exceeds file size");
  writable::raws out(len);
  if (len > 0) std::memcpy(RAW(out), view.data + off, len);
  return attach_amiga_attrs(out, var_interpreter, len, is_variable_length);
}

[[cpp11::register]]
SEXP cpp_encode_chunk(SEXP val,
                      std::string amiga_type = "",
                      double byte_length = NA_REAL,
                      SEXP context = R_NilValue) {
  
  // Auto-read attributes from `val` when explicit arguments aren't supplied
  if (amiga_type.empty()) {
    SEXP attr_type = Rf_getAttrib(val, Rf_install("amiga_type"));
    if (attr_type != R_NilValue && TYPEOF(attr_type) == STRSXP && Rf_length(attr_type) > 0) {
      amiga_type = CHAR(STRING_ELT(attr_type, 0));
    } else {
      throw std::invalid_argument("amiga_type must be provided or attached as an attribute");
    }
  }
  if (std::isnan(byte_length)) {
    SEXP attr_len = Rf_getAttrib(val, Rf_install("byte_length"));
    if (attr_len != R_NilValue && Rf_length(attr_len) > 0) {
      byte_length = Rf_asReal(attr_len);
    }
  }
  size_t fixed_len = std::isnan(byte_length) ? 0 : static_cast<size_t>(byte_length);
  
  if (amiga_type == "raw" || amiga_type == "guess") {
    if (TYPEOF(val) != RAWSXP) throw std::invalid_argument("Expected raw vector for type '" + amiga_type + "'");
    size_t n = static_cast<size_t>(Rf_length(val));
    if (fixed_len > 0 && n != fixed_len) {
      throw std::invalid_argument("Raw vector length does not match fixed byte_length");
    }
    writable::raws out(n);
    if (n > 0) std::memcpy(RAW(out), RAW(val), n);
    return out;
  }
  
  if (amiga_type == "amiga_basic_tokens") {
    if (TYPEOF(val) != STRSXP) {
      throw std::invalid_argument("Expected character vector for 'amiga_basic_tokens'");
    }
    auto tbl = token_table_from_context(context);
    auto syms = symbols_from_context(context);
    
    // 1. Load all existing raw token lines from context$fields$Tokens (if provided)
    SEXP fields = get_list_element(context, "fields");
    SEXP all_tok_sexp = get_list_element(fields, "Tokens");
    SEXP target_ids_sexp = get_list_element(context, "target_node_ids");
    
    std::vector<std::vector<uint8_t>> all_lines;
    std::unordered_map<int, size_t> id_to_pos;
    if (all_tok_sexp != R_NilValue && TYPEOF(all_tok_sexp) == VECSXP) {
      R_xlen_t n_all = Rf_xlength(all_tok_sexp);
      all_lines.resize(static_cast<size_t>(n_all));
      SEXP all_ids_sexp = Rf_getAttrib(all_tok_sexp, Rf_install("node_ids"));
      for (R_xlen_t i = 0; i < n_all; ++i) {
        cpp11::raws r(VECTOR_ELT(all_tok_sexp, i));
        all_lines[static_cast<size_t>(i)].assign(r.begin(), r.end());
        if (all_ids_sexp != R_NilValue && TYPEOF(all_ids_sexp) == INTSXP) {
          id_to_pos[INTEGER(all_ids_sexp)[i]] = static_cast<size_t>(i);
        }
      }
    }
    
    // 2. Encode the modified line(s) and substitute them into `all_lines`
    R_xlen_t count = Rf_length(val);
    std::vector<size_t> modified_positions;
    modified_positions.reserve(static_cast<size_t>(count));
    
    for (R_xlen_t k = 0; k < count; ++k) {
      auto enc = amigasuite::encode_amiga_basic_tokens(
        CHAR(STRING_ELT(val, k)), tbl, syms);
      if (!all_lines.empty() && target_ids_sexp != R_NilValue &&
          TYPEOF(target_ids_sexp) == INTSXP && k < Rf_length(target_ids_sexp)) {
        int nid = INTEGER(target_ids_sexp)[k];
        auto it = id_to_pos.find(nid);
        if (it != id_to_pos.end()) {
          all_lines[it->second] = std::move(enc);
          modified_positions.push_back(it->second);
          continue;
        }
      }
      modified_positions.push_back(all_lines.size());
      all_lines.push_back(std::move(enc));
    }
    
    // 3. Compact `syms` across all program lines and remap indices in place
    bool symbols_compacted = amigasuite::compact_basic_symbols(all_lines, syms, tbl);
    
    // 4. Build `encoded` list of raw token vectors
    bool return_all = symbols_compacted || (modified_positions.size() == all_lines.size());
    std::vector<size_t> out_indices;
    if (return_all) {
      out_indices.resize(all_lines.size());
      std::iota(out_indices.begin(), out_indices.end(), 0);
    } else {
      out_indices = modified_positions;
    }
    
    SEXP encoded = PROTECT(Rf_allocVector(VECSXP, static_cast<R_xlen_t>(out_indices.size())));
    for (size_t idx = 0; idx < out_indices.size(); ++idx) {
      const auto& buf = all_lines[out_indices[idx]];
      SEXP r_vec = Rf_allocVector(RAWSXP, static_cast<R_xlen_t>(buf.size()));
      if (!buf.empty()) {
        std::memcpy(RAW(r_vec), buf.data(), buf.size());
      }
      SET_VECTOR_ELT(encoded, static_cast<R_xlen_t>(idx), r_vec);
    }
    
    // 5. Serialize compacted `syms` as Pascal strings
    size_t total_sym_bytes = 0;
    for (const auto& s : syms) {
      total_sym_bytes += 1 + (s.size() > 255 ? 255 : s.size());
    }
    SEXP sym_sexp = PROTECT(Rf_allocVector(RAWSXP, static_cast<R_xlen_t>(total_sym_bytes)));
    uint8_t* dst = reinterpret_cast<uint8_t*>(RAW(sym_sexp));
    size_t pos = 0;
    for (const auto& s : syms) {
      uint8_t n = static_cast<uint8_t>(s.size() > 255 ? 255 : s.size());
      dst[pos++] = n;
      if (n > 0) {
        std::memcpy(dst + pos, s.data(), n);
        pos += n;
      }
    }
    
    SEXP all_ids_sexp = (all_tok_sexp != R_NilValue)
      ? Rf_getAttrib(all_tok_sexp, Rf_install("node_ids"))
        : R_NilValue;
    bool has_all_ids = return_all && all_ids_sexp != R_NilValue && TYPEOF(all_ids_sexp) == INTSXP;
    
    int n_out = has_all_ids ? 3 : 2;
    SEXP res = PROTECT(Rf_allocVector(VECSXP, n_out));
    SET_VECTOR_ELT(res, 0, encoded);
    SET_VECTOR_ELT(res, 1, sym_sexp);
    if (has_all_ids) SET_VECTOR_ELT(res, 2, all_ids_sexp);
    
    SEXP nms = PROTECT(Rf_allocVector(STRSXP, n_out));
    SET_STRING_ELT(nms, 0, Rf_mkChar("value"));
    SET_STRING_ELT(nms, 1, Rf_mkChar("SymbolTable"));
    if (has_all_ids) SET_STRING_ELT(nms, 2, Rf_mkChar("value_node_ids"));
    Rf_setAttrib(res, R_NamesSymbol, nms);
    
    UNPROTECT(4);
    return res;
  }
  if (amiga_type == "amiga_basic_protected") {
    if (Rf_inherits(val, "amiga_raw") && TYPEOF(val) == RAWSXP) {
      size_t n = static_cast<size_t>(Rf_xlength(val));
      if (n < 1 || RAW(val)[0] != 0xF5) {
        throw std::invalid_argument("Expected tokenised 'amiga-basic' object starting with 0xF5");
      }
      auto enc = amigasuite::Codec::crypt_amiga_basic(
        reinterpret_cast<const uint8_t*>(RAW(val)) + 1, n - 1, false
      );
      return to_cpp11_raws(enc);
    }
    throw std::invalid_argument("Expected an 'amiga-basic' object for 'amiga_basic_protected'");
  }
  if (amiga_type == "iff_body") {
    if (Rf_inherits(val, "amiga_bitmap")) {
      return cpp_encode_chunk(val, "amiga_bitmap", byte_length, context);
    }
    if (Rf_inherits(val, "amiga_sample")) {
      return cpp_encode_chunk(val, "amiga_sample", byte_length, context);
    }
    if (TYPEOF(val) == RAWSXP) {
      return val;
    }
    throw std::invalid_argument("Unsupported value type for 'iff_body'");
  }
  
  if (amiga_type == "anim_dlta") {
    // Expects `val` = target frame amiga_bitmap (or list(curr = bmp, prev = prev_bmp))
    SEXP curr_bmp = (TYPEOF(val) == VECSXP && !Rf_inherits(val, "amiga_bitmap"))
    ? get_list_element(val, "curr")
      : val;
    if (!Rf_inherits(curr_bmp, "amiga_bitmap")) {
      throw std::invalid_argument("Expected an 'amiga_bitmap' for 'anim_dlta'");
    }
    SEXP dims = Rf_getAttrib(curr_bmp, R_DimSymbol);
    int h = INTEGER(dims)[0];
    int w = INTEGER(dims)[1];
    int depth = raw_to_int(Rf_getAttrib(curr_bmp, Rf_install("depth")), 1);
    
    cpp11::raws curr_planar = amigasuite::encode_planar(
      cpp11::as_cpp<cpp11::integers_matrix<>>(curr_bmp), depth, "interleaved", 0
    );
    
    SEXP prev_bmp = (TYPEOF(val) == VECSXP && !Rf_inherits(val, "amiga_bitmap"))
      ? get_list_element(val, "prev")
        : R_NilValue;
    if (!Rf_inherits(prev_bmp, "amiga_bitmap")) {
      throw std::invalid_argument("Reference 'prev' amiga_bitmap required for 'anim_dlta'");
    }
    cpp11::raws prev_planar = amigasuite::encode_planar(
      cpp11::as_cpp<cpp11::integers_matrix<>>(prev_bmp), depth, "interleaved", 0
    );
    
    auto packed = amigasuite::Codec::encode_anim_op5(
      reinterpret_cast<const uint8_t*>(RAW(prev_planar)),
      reinterpret_cast<const uint8_t*>(RAW(curr_planar)),
      static_cast<size_t>(curr_planar.size()),
      w, h, depth
    );
    return to_cpp11_raws(packed);
  }
  
  if (amiga_type == "amiga_bitmap") {
    if (!Rf_isMatrix(val) || TYPEOF(val) != INTSXP) {
      throw std::invalid_argument("Expected integer matrix for 'amiga_bitmap'");
    }
    SEXP depth_attr = Rf_getAttrib(val, Rf_install("depth"));
    if (depth_attr == R_NilValue) {
      throw std::invalid_argument("'amiga_bitmap' object is missing 'depth' attribute");
    }
    int depth = Rf_asInteger(depth_attr);
    SEXP pp_attr = Rf_getAttrib(val, Rf_install("plane_pick"));
    int plane_pick = (pp_attr != R_NilValue) ? Rf_asInteger(pp_attr) : 0;
    std::string layout = layout_from_context(context);
    
    cpp11::integers_matrix<> mat(val);
    return cpp11::as_sexp(amigasuite::encode_planar(mat, depth, layout, plane_pick));
  }
  
  if (amiga_type == "tracker_pattern") {
    if (TYPEOF(val) != VECSXP) {
      throw std::invalid_argument("Expected data.frame for 'tracker_pattern'");
    }
    SEXP note_s   = get_list_element(val, "note");
    SEXP period_s = get_list_element(val, "period");
    SEXP sample_s = get_list_element(val, "sample");
    SEXP effect_s = get_list_element(val, "effect");
    
    if (TYPEOF(effect_s) != STRSXP) {
      throw std::invalid_argument("'effect' column must be a character vector of 3-digit hex codes");
    }
    
    SEXP resolved_periods = period_s;
    int n_prot = 0;
    if (note_s != R_NilValue) {
      cpp11::function rev_lut = cpp11::package("amigasuite")["reverse_lookup"];
      resolved_periods = PROTECT(rev_lut(
        note_s,
        cpp11::named_arg("table_name") = "ProTrackerNotes",
        cpp11::named_arg("mode") = "closest"
      ));
      n_prot = 1;
    }
    
    R_xlen_t n_cells = Rf_xlength(resolved_periods);
    if (n_cells == 0 || n_cells % 64 != 0) {
      if (n_prot) UNPROTECT(n_prot);
      throw std::invalid_argument("tracker_pattern must contain 64 * n_channels rows");
    }
    int n_channels = static_cast<int>(n_cells / 64);
    
    if (!R_IsNA(byte_length) && static_cast<size_t>(n_cells) * 4 != static_cast<size_t>(byte_length)) {
      if (n_prot) UNPROTECT(n_prot);
      throw std::invalid_argument("tracker_pattern size does not match expected channel count");
    }
    
    SEXP row_s  = get_list_element(val, "row");
    SEXP chan_s = get_list_element(val, "channel");
    if (row_s == R_NilValue || chan_s == R_NilValue ||
        Rf_xlength(row_s) != n_cells || Rf_xlength(chan_s) != n_cells) {
      if (n_prot) UNPROTECT(n_prot);
      throw std::invalid_argument("tracker_pattern must contain valid 'row' and 'channel' columns");
    }
    
    cpp11::integers rows  = cpp11::as_integers(row_s);
    cpp11::integers chans = cpp11::as_integers(chan_s);
    for (R_xlen_t i = 0; i < n_cells; ++i) {
      int exp_row  = static_cast<int>(i / n_channels) + 1;
      int exp_chan = static_cast<int>(i % n_channels) + 1;
      if (rows[i] != exp_row || chans[i] != exp_chan) {
        if (n_prot) UNPROTECT(n_prot);
        throw std::invalid_argument(
            "Invalid tracker_pattern grid at cell " + std::to_string(i + 1) +
              ": expected row " + std::to_string(exp_row) + ", channel " + std::to_string(exp_chan) +
              ", got row " + std::to_string(rows[i]) + ", channel " + std::to_string(chans[i])
        );
      }
    }
    
    cpp11::doubles per = cpp11::as_doubles(resolved_periods);
    cpp11::integers smp = cpp11::as_integers(sample_s);
    
    writable::raws out(static_cast<size_t>(n_cells) * 4);
    uint8_t* dst = reinterpret_cast<uint8_t*>(RAW(out));
    
    for (R_xlen_t i = 0; i < n_cells; ++i) {
      uint16_t p_val = check_bounds<uint16_t>(static_cast<int64_t>(std::llround(per[i])), 0, 4095, "period");
      uint8_t s_val  = check_bounds<uint8_t>(smp[i], 0, 31, "sample");
      
      std::string eff_str(CHAR(STRING_ELT(effect_s, i)));
      size_t parsed_chars = 0;
      unsigned long eff_raw = eff_str.empty() ? 0UL : std::stoul(eff_str, &parsed_chars, 16);
      if (parsed_chars != eff_str.size() || eff_raw > 0xFFFUL) {
        if (n_prot) UNPROTECT(n_prot);
        throw std::invalid_argument("Invalid hex effect code: '" + eff_str + "' (expected '000'..'FFF')");
      }
      uint16_t eff12 = static_cast<uint16_t>(eff_raw);
      
      size_t pos = static_cast<size_t>(i) * 4;
      dst[pos]     = (s_val & 0xF0) | static_cast<uint8_t>((p_val >> 8) & 0x0F);
      dst[pos + 1] = static_cast<uint8_t>(p_val & 0xFF);
      dst[pos + 2] = static_cast<uint8_t>((s_val & 0x0F) << 4) | static_cast<uint8_t>((eff12 >> 8) & 0x0F);
      dst[pos + 3] = static_cast<uint8_t>(eff12 & 0xFF);
    }
    
    if (n_prot) UNPROTECT(n_prot);
    return out;
  }
  
  if (amiga_type == "amiga_sample") {
    if (TYPEOF(val) == RAWSXP) {
      return val;
    }
    int bit_depth = 8;
    SEXP bd_attr = Rf_getAttrib(val, Rf_install("bit_depth"));
    if (bd_attr != R_NilValue && Rf_length(bd_attr) > 0) {
      int b = Rf_asInteger(bd_attr);
      if (b == 8 || b == 16) bit_depth = b;
    }
    std::string comp_str = "none";
    SEXP comp_attr = Rf_getAttrib(val, Rf_install("compression"));
    if (comp_attr != R_NilValue && Rf_length(comp_attr) > 0) {
      comp_str = std::string(CHAR(STRING_ELT(comp_attr, 0)));
    }
    
    cpp11::integers ints = cpp11::as_integers(val);
    R_xlen_t total = ints.size();
    int bytes_per_sample = bit_depth / 8;
    std::vector<uint8_t> raw_pcm(static_cast<size_t>(total) * static_cast<size_t>(bytes_per_sample));
    
    for (R_xlen_t i = 0; i < total; ++i) {
      if (bit_depth == 8) {
        int8_t s8 = check_bounds<int8_t>(ints[i], -128, 127, "8-bit sample");
        raw_pcm[static_cast<size_t>(i)] = static_cast<uint8_t>(s8);
      } else {
        int16_t s16 = check_bounds<int16_t>(ints[i], -32768, 32767, "16-bit sample");
        uint16_t u16 = static_cast<uint16_t>(s16);
        size_t pos = static_cast<size_t>(i) * 2;
        raw_pcm[pos]     = static_cast<uint8_t>((u16 >> 8) & 0xFF);
        raw_pcm[pos + 1] = static_cast<uint8_t>(u16 & 0xFF);
      }
    }
    
    if (bit_depth == 8 && comp_str == "fibonacci" && !raw_pcm.empty()) {
      static const int8_t fib_tbl[16] = {-34, -21, -13, -8, -5, -3, -2, -1, 0, 1, 2, 3, 5, 8, 13, 21};
      size_t n = raw_pcm.size();
      size_t packed_len = 2 + (n + 1) / 2;
      writable::raws out(packed_len);
      uint8_t* dst = reinterpret_cast<uint8_t*>(RAW(out));
      dst[0] = 0;
      dst[1] = raw_pcm[0];
      int8_t cur = static_cast<int8_t>(raw_pcm[0]);
      
      auto best_nib = [&](int8_t target) -> uint8_t {
        int best_idx = 8;
        int best_err = 9999;
        for (int k = 0; k < 16; ++k) {
          int8_t cand = static_cast<int8_t>(cur + fib_tbl[k]);
          int err = std::abs(static_cast<int>(target) - static_cast<int>(cand));
          if (err < best_err) { best_err = err; best_idx = k; }
        }
        cur = static_cast<int8_t>(cur + fib_tbl[best_idx]);
        return static_cast<uint8_t>(best_idx);
      };
      
      for (size_t i = 0; i < n; i += 2) {
        uint8_t hi = best_nib(static_cast<int8_t>(raw_pcm[i]));
        uint8_t lo = (i + 1 < n) ? best_nib(static_cast<int8_t>(raw_pcm[i + 1])) : 8;
        dst[2 + (i / 2)] = (hi << 4) | lo;
      }
      return out;
    }
    
    writable::raws out(raw_pcm.size());
    if (!raw_pcm.empty()) {
      std::memcpy(RAW(out), raw_pcm.data(), raw_pcm.size());
    }
    return out;
  }
  
  if (amiga_type == "amiga_timeval") {
    if (!Rf_isNumeric(val) || Rf_length(val) != 1) {
      throw std::invalid_argument("Expected scalar numeric seconds for 'amiga_timeval'");
    }
    return to_cpp11_raws(amigasuite::Codec::encode_timeval(Rf_asReal(val)));
  }
  
  if (amiga_type == "palette0" || amiga_type == "rgb24") {
    if (TYPEOF(val) != STRSXP) {
      throw std::invalid_argument("Expected character hex color vector for '" + amiga_type + "'");
    }
    int n = Rf_length(val);
    std::vector<std::string> hex(n);
    for (int i = 0; i < n; ++i) hex[i] = CHAR(STRING_ELT(val, i));
    return to_cpp11_raws(
      amiga_type == "palette0"
    ? amigasuite::Codec::encode_palette0(hex)
      : amigasuite::Codec::encode_rgb24(hex)
    );
  }
  
  if (amiga_type == "string_ascii" || amiga_type == "string_null" || amiga_type == "string_nullpadded") {
    if (TYPEOF(val) != STRSXP || Rf_length(val) < 1) {
      throw std::invalid_argument("Expected character vector for '" + amiga_type + "'");
    }
    std::string s(CHAR(STRING_ELT(val, 0)));
    if (amiga_type == "string_ascii") {
      return to_cpp11_raws(amigasuite::Codec::encode_string(s, fixed_len, false));
    }
    if (amiga_type == "string_null") {
      if (fixed_len > 0 && s.size() >= fixed_len) {
        throw std::invalid_argument("String exceeds fixed null-terminated byte_length");
      }
      return to_cpp11_raws(amigasuite::Codec::encode_string(s, fixed_len, true));
    }
    // string_nullpadded: allow variable-length (fixed_len == 0) or fixed-width truncation
    size_t out_len = (fixed_len > 0) ? fixed_len : s.size();
    writable::raws out(out_len);
    if (out_len > 0) {
      std::memset(RAW(out), 0, out_len);
      size_t copy_len = std::min(s.size(), out_len);
      if (copy_len > 0) std::memcpy(RAW(out), s.data(), copy_len);
    }
    return out;
  }
  
  if (amiga_type == "uint8_null") {
    if (!Rf_isNumeric(val) && TYPEOF(val) != LGLSXP && TYPEOF(val) != RAWSXP) {
      throw std::invalid_argument("Expected integer or raw vector for 'uint8_null'");
    }
    R_xlen_t n = Rf_xlength(val);
    std::vector<uint8_t> bytes;
    bytes.reserve(static_cast<size_t>(n) + 1);
    if (TYPEOF(val) == RAWSXP) {
      const uint8_t* p = reinterpret_cast<const uint8_t*>(RAW(val));
      for (R_xlen_t i = 0; i < n; ++i) {
        if (p[i] == 0x00) break;
        bytes.push_back(p[i]);
      }
    } else {
      cpp11::integers iv = cpp11::as_integers(val);
      for (R_xlen_t i = 0; i < n; ++i) {
        if (iv[i] == NA_INTEGER) {
          throw std::invalid_argument("uint8_null cannot contain NA");
        }
        uint8_t b = check_bounds<uint8_t>(iv[i], 1, 255, "uint8_null");
        bytes.push_back(b);
      }
    }
    bytes.push_back(0x00);
    return to_cpp11_raws(bytes);
  }
  
  // Integer types: coerce numeric/integer vector to double vector for uniform bounds checking
  if (Rf_isNumeric(val) || TYPEOF(val) == LGLSXP) {
    cpp11::doubles nums = cpp11::as_doubles(val);
    amigasuite::ByteWriter w;
    for (double d : nums) {
      if (std::isnan(d)) throw std::invalid_argument("NA values cannot be encoded to binary");
      int64_t v = static_cast<int64_t>(std::llround(d));
      
      if (amiga_type == "int8") {
        w.write_i8(check_bounds<int8_t>(v, -128, 127, "int8"));
      } else if (amiga_type == "uint8") {
        w.write_u8(check_bounds<uint8_t>(v, 0, 255, "uint8"));
      } else if (amiga_type == "int16") {
        w.write_i16_be(check_bounds<int16_t>(v, -32768, 32767, "int16"));
      } else if (amiga_type == "uint16") {
        w.write_u16_be(check_bounds<uint16_t>(v, 0, 65535, "uint16"));
      } else if (amiga_type == "int32") {
        w.write_i32_be(check_bounds<int32_t>(v, -2147483648LL, 2147483647LL, "int32"));
      } else if (amiga_type == "uint32") {
        w.write_u32_be(check_bounds<uint32_t>(v, 0, 4294967295LL, "uint32"));
      } else {
        throw std::invalid_argument("Unsupported numeric amiga_type: " + amiga_type);
      }
    }
    return to_cpp11_raws(w.buf);
  }
  
  throw std::invalid_argument("Unsupported amiga_type for encoding: " + amiga_type);
}

[[cpp11::register]]
SEXP cpp_compress_byterun1(cpp11::raws data, int row_bytes) {
  auto packed = amigasuite::Codec::compress_byterun1(
    reinterpret_cast<const uint8_t*>(RAW(data)),
    static_cast<size_t>(data.size()),
    static_cast<size_t>(row_bytes)
  );
  cpp11::writable::raws out(packed.size());
  if (!packed.empty()) {
    std::memcpy(RAW(out), packed.data(), packed.size());
  }
  return out;
}

[[cpp11::register]]
cpp11::integers cpp_backfill_icon(cpp11::integers mat, int nrow, int ncol,
                                  int bg_val = 0, int fill_val = 1) {
  R_xlen_t total = static_cast<R_xlen_t>(nrow) * static_cast<R_xlen_t>(ncol);
  if (mat.size() != total || nrow <= 0 || ncol <= 0) {
    throw std::invalid_argument("Matrix dimensions do not match nrow * ncol");
  }
  
  writable::integers out(mat);
  std::vector<uint8_t> visited(static_cast<size_t>(total), 0);
  std::vector<int> queue;
  queue.reserve(static_cast<size_t>(total));
  
  auto try_push = [&](int r, int c) {
    if (r < 0 || r >= nrow || c < 0 || c >= ncol) return;
    size_t idx = static_cast<size_t>(c) * static_cast<size_t>(nrow) + static_cast<size_t>(r);
    if (!visited[idx] && out[static_cast<R_xlen_t>(idx)] == bg_val) {
      visited[idx] = 1;
      out[static_cast<R_xlen_t>(idx)] = fill_val;
      queue.push_back(static_cast<int>(idx));
    }
  };
  
  // Seed all 4 outer borders
  for (int c = 0; c < ncol; ++c) {
    try_push(0, c);
    try_push(nrow - 1, c);
  }
  for (int r = 1; r < nrow - 1; ++r) {
    try_push(r, 0);
    try_push(r, ncol - 1);
  }
  
  // 4-connected BFS flood-fill (column-major R layout)
  size_t head = 0;
  while (head < queue.size()) {
    int idx = queue[head++];
    int r = idx % nrow;
    int c = idx / nrow;
    try_push(r - 1, c);
    try_push(r + 1, c);
    try_push(r, c - 1);
    try_push(r, c + 1);
  }
  
  return out;
}

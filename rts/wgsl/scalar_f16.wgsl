// Start of scalar_f16.wgsl
//
// Support functions for f16, which need the 'shader-f16' feature and the
// 'enable f16' directive.  They are only included in programs that use f16.

//// Mathematical functions ////

fn futrts_sqrt16(a: f16) -> f16 { return sqrt(a); }
fn futrts_rsqrt16(a: f16) -> f16 { return inverseSqrt(a); }
//fn futrts_cbrt16(a: f16) -> f16 { return ???; }
fn futrts_log16(a: f16) -> f16 { return log(a); }
fn futrts_log10_16(a: f16) -> f16 { return log(a) / log(10); }
fn futrts_log1p_16(a: f16) -> f16 { return log(1.0 + a); }
fn futrts_log2_16(a: f16) -> f16 { return log2(a); }
fn futrts_exp16(a: f16) -> f16 { return exp(a); }
fn futrts_sin16(a: f16) -> f16 { return sin(a); }
fn futrts_sinpi16(a: f16) -> f16 { return sin(a * 3.14159265358979323846); }
fn futrts_sinh16(a: f16) -> f16 { return sinh(a); }
fn futrts_cos16(a: f16) -> f16 { return cos(a); }
fn futrts_cospi16(a: f16) -> f16 { return cos(a * 3.14159265358979323846); }
fn futrts_cosh16(a: f16) -> f16 { return cosh(a); }
fn futrts_tan16(a: f16) -> f16 { return tan(a); }
fn futrts_tanpi16(a: f16) -> f16 { return tan(a * 3.14159265358979323846); }
fn futrts_tanh16(a: f16) -> f16 { return tanh(a); }
fn futrts_asin16(a: f16) -> f16 { return asin(a); }
fn futrts_asinpi16(a: f16) -> f16 { return asin(a) / 3.14159265358979323846; }
fn futrts_asinh16(a: f16) -> f16 { return asinh(a); }
fn futrts_acos16(a: f16) -> f16 { return acos(a); }
fn futrts_acospi16(a: f16) -> f16 { return acos(a) / 3.14159265358979323846; }
fn futrts_acosh16(a: f16) -> f16 { return acosh(a); }
fn futrts_atan16(a: f16) -> f16 { return atan(a); }
fn futrts_atanpi16(a: f16) -> f16 { return atan(a) / 3.14159265358979323846; }
fn futrts_atanh16(a: f16) -> f16 { return atanh(a); }
fn futrts_round_16(a: f16) -> f16 { return round(a); }
fn futrts_ceil16(a: f16) -> f16 { return ceil(a); }
fn futrts_floor16(a: f16) -> f16 { return floor(a); }
fn futrts_trunc16(a: f16) -> f16 { return trunc(a); }
fn futrts_ldexp16(a: f16, b: i32) -> f16 { return ldexp(a, b); }
fn futrts_atan2_16(a: f16, b: f16) -> f16 { if (a == 0 && b == 0) { return 0; } return atan2(a, b); }
fn futrts_atan2pi_16(a: f16, b: f16) -> f16 { return futrts_atan2_16(a, b) / 3.14159265358979323846; }

fn futrts_cond_f16(x: bool, y: f16, z: f16) -> f16 { return select(z, y, x); }

fn futrts_round16(x: f16) -> f16 { return round(x); }
fn futrts_lerp16(a: f16, b: f16, t: f16) -> f16 { return mix(a, b, t); }
fn futrts_mad16(a: f16, b: f16, c: f16) -> f16 { return a * b + c; }
fn futrts_fma16(a: f16, b: f16, c: f16) -> f16 { return fma(a, b, c); }

fn fmod_f16(a: f16, b: f16) -> f16 {
  let r = a % b;
  if (r == 0) { return f16(bitcast<f32>(bitcast<u32>(f32(b)) & 0x80000000u)); }
  if ((r < 0) != (b < 0)) { return r + b; }
  return r;
}

//// Bit patterns ////

// WGSL has no 16-bit integer type, so an f16 bit pattern is carried in the low
// half of a 32-bit word.  The obvious way to convert is 'bitcast<vec2<f16>>',
// which is valid WGSL, but is not implemented by every WGSL front end: naga
// (used by Firefox) mistypes the result, and every shader containing one fails
// to compile.  The pack/unpack builtins are defined to be exactly the IEEE 754
// binary16 encoding, and are implemented everywhere.
fn f16_from_bits(w: u32) -> f16 { return f16(unpack2x16float(w).x); }
fn f16_to_bits(x: f16) -> u32 { return pack2x16float(vec2<f32>(f32(x), 0.0)); }
fn futrts_to_bits16(a: f16) -> i16 { return norm_i16(bitcast<i32>(f16_to_bits(a))); }
fn futrts_from_bits16(a: i16) -> f16 { return f16_from_bits(bitcast<u32>(a)); }

fn unpack_f16(w: i32, offset: i32) -> f16 {
    return f16_from_bits(bitcast<u32>(w) >> bitcast<u32>(offset * 16));
}

fn fmin16(x: f16, y: f16) -> f16 { return f16(fmin32(f32(x), f32(y))); }
fn fmax16(x: f16, y: f16) -> f16 { return f16(fmax32(f32(x), f32(y))); }

//// Classification ////

fn futrts_isnan16(x: f16) -> bool {
    let bits = f16_to_bits(x);
    let exponent = (bits >> 10) & 0x1F;
    let mantissa = bits & 0x3ff;

    // If the exponent field is all 1s, and mantissa is nonzero, x is a NaN.
    return (exponent == 0x1f && mantissa != 0);
}

fn futrts_isinf16(x: f16) -> bool {
    let bits = f16_to_bits(x);
    let exponent = (bits >> 10) & 0x1F;
    let mantissa = bits & 0x3ff;

    // If the exponent field is all 1s, and mantissa is zero, x is an infinity.
    return (exponent == 0x1f && mantissa == 0);
}

//// Conversions ////

fn f16_to_u8(a: f16) -> i8 {
  return f32_to_u8(f32(a));
}

fn f16_to_i8(a: f16) -> i8 {
  return f32_to_i8(f32(a));
}

fn u8_to_f16(a: i8) -> f16 {
  return f16(bitcast<u32>(a));
}

fn f16_to_u16(a: f16) -> i16 {
  return f32_to_u16(f32(a));
}

fn f16_to_i16(a: f16) -> i16 {
  return f32_to_i16(f32(a));
}

fn u16_to_f16(a: i16) -> f16 {
  return f16(bitcast<u32>(a));
}

//// Special values ////

fn f16_inf_helper() -> u32 { return 0x7c00u; }
fn f16_neg_inf_helper() -> u32 { return 0xfc00u; }
fn f16_nan_helper() -> u32 { return 0xffffu; }

fn f16_inf() -> f16 {
  return f16_from_bits(f16_inf_helper());
}

fn f16_neg_inf() -> f16 {
  return f16_from_bits(f16_neg_inf_helper());
}

fn f16_nan() -> f16 {
  return f16_from_bits(f16_nan_helper());
}

fn f16_to_u32(a: f16) -> i32 {
  return f32_to_u32(f32(a));
}

fn f16_to_i32(a: f16) -> i32 {
  return f32_to_i32(f32(a));
}

fn u32_to_f16(a: i32) -> f16 {
  return f16(bitcast<u32>(a));
}

fn u64_to_f16(a: i64) -> f16 {
  return f16(u64_to_f32(a));
}

fn i64_to_f16(a: i64) -> f16 {
  return f16(i64_to_f32(a));
}

fn f16_to_u64(a: f16) -> i64 {
  return f32_to_u64(f32(a));
}

fn f16_to_i64(a: f16) -> i64 {
  return f32_to_i64(f32(a));
}

// End of of scalar_f16.wgsl

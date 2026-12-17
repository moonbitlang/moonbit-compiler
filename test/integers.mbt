// These wrappers let the test drive Wasm GC values using two 64-bit words.
fn widen(x : UInt64) -> UInt128 = "%u64_to_u128"
fn low_word(x : UInt128) -> UInt64 = "%u128_to_u64"
fn signed(x : UInt128) -> Int128 = "%u128.to_i128_reinterpret"
fn narrow(x : UInt128) -> Int8 = "%u128_to_i8"
fn from_i8(x : Int8) -> Int128 = "%i8_to_i128"
fn as_double(x : UInt128) -> Double = "%u128_to_f64"
fn saturate(x : Double) -> UInt128 = "%f64_to_u128_saturate"
fn compare(x : Int128, y : Int128) -> Int = "%i128_compare"
fn compare_u(x : UInt128, y : UInt128) -> Int = "%u128_compare"
fn truncate(x : Double) -> UInt128 = "%f64_to_u128"
fn popcnt(x : Int8) -> Int = "%i8_popcnt"
fn get8(a : FixedArray[Int8], i : Int) -> Int8 = "%fixedarray.get"
fn get128(a : FixedArray[Int128], i : Int) -> Int128 = "%fixedarray.get"
fn make128(n : Int) -> FixedArray[Int128] = "%fixedarray.make_uninit"

pub fn words(hi : UInt64, lo : UInt64) -> UInt128 { (widen(hi) << 64) | widen(lo) }
pub fn lo(x : UInt128) -> UInt64 { low_word(x) }
pub fn hi(x : UInt128) -> UInt64 { low_word(x >> 64) }
pub fn to_double(x : UInt128) -> Double { as_double(x) }
pub fn from_double(x : Double) -> UInt128 { saturate(x) }
pub fn to_i8(x : UInt128) -> Int8 { narrow(x) }
pub fn extend(x : Int8) -> Int128 { from_i8(x) }
pub fn add(x : UInt128, y : UInt128) -> UInt128 { x + y }
pub fn sub(x : Int128, y : Int128) -> Int128 { x - y }
pub fn mul(x : Int128, y : Int128) -> Int128 { x * y }
pub fn div(x : Int128, y : Int128) -> Int128 { x / y }
pub fn rem(x : Int128, y : Int128) -> Int128 { x % y }
pub fn udiv(x : UInt128, y : UInt128) -> UInt128 { x / y }
pub fn urem(x : UInt128, y : UInt128) -> UInt128 { x % y }
pub fn sign(x : Int128) -> Int { compare(x, 0) }
pub fn cmp_top(x : UInt128) -> Int { compare_u(1 << 127, x) }
pub fn lt(x : UInt128, y : UInt128) -> Bool { signed(x) < signed(y) }
pub fn ult(x : UInt128, y : UInt128) -> Bool { x < y }
pub fn shl(x : Int128, n : Int) -> Int128 { x << n }
pub fn shr(x : Int128, n : Int) -> Int128 { x >> n }
pub fn ushr(x : UInt128, n : Int) -> UInt128 { x >> n }
pub fn add8(x : Int8, y : Int8) -> Int8 { x + y }
pub fn neg8(x : Int8) -> Int8 { -x }
pub fn div8(x : Int8, y : Int8) -> Int8 { x / y }
pub fn rem8(x : Int8, y : Int8) -> Int8 { x % y }
pub fn bits8(x : Int8) -> Int { popcnt(x) }
pub fn packed(x : Int8) -> Int8 { get8([x, -1], 0) }
pub fn zero(n : Int) -> Bool { get128(make128(n), 0) == 0 }

const MIN8 : Int8 = -128
const NEG8 : Int8 = -MIN8
const SHIFT8 : Int8 = 0b0111_1111 + 1 >> 7
const TOP : UInt128 = 1 << 127
const MAX : UInt128 = 0xffff_ffff_ffff_ffff_ffff_ffff_ffff_ffff
const PRODUCT : UInt128 = (18446744073709551616 + 1) * 18446744073709551615
const MIN : Int128 = -170141183460469231731687303715884105728
const QUOTIENT : Int128 = MIN / 3
const REMAINDER : Int128 = MIN % 3

pub fn folded() -> Bool {
  NEG8 == -128 && SHIFT8 == -1 && TOP >> 127 == 1 &&
  PRODUCT == MAX && MAX + 1 == 0 &&
  QUOTIENT == -56713727820156410577229101238628035242 && REMAINDER == -2
}

pub fn neg_literal() -> Int8 { -(-128 : Int8) }
pub fn div_literal() -> Int8 { (-128 : Int8) / -1 }

pub fn unused_div(x : Int8, y : Int8) -> Int {
  let _quotient = x / y
  0
}

pub fn unused_cast(x : Double) -> Int {
  let _integer = truncate(x)
  0
}

pub fn classify8(x : Int8) -> Int {
  match x {
    -128..<-1 => 1
    -1 => 2
    0..=127 => 3
  }
}

pub fn classify(x : Int128) -> Int {
  match x {
    MIN..<-5 => 1
    -5..=8 => 2
    9..=170141183460469231731687303715884105727 => 3
  }
}

pub fn classify_u(x : UInt128) -> Int {
  match x {
    0..<18446744073709551616 => 1
    18446744073709551616..<TOP => 2
    TOP..=MAX => 3
  }
}

pub fn count(start : Int8, end : Int8) -> Int {
  let mut n = 0
  for i in start..=end {
    n = n + 1
    if n > 256 { break }
    if i == end { continue }
  }
  n
}

pub fn count_u(start : UInt128) -> Int {
  let mut n = 0
  for _ in start..=MAX {
    n = n + 1
    if n > 5 { break }
  }
  n
}

pub fn after(start : Int, end : Int) -> Int {
  for i in start..=end { } else { i }
}

fn main {}

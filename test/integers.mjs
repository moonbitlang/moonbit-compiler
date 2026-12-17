// Run with dune runtest and a Node.js version supporting Wasm GC.
import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import { readFileSync, writeFileSync } from "node:fs";

const source = readFileSync("integers.mbt", "utf8");
const names = Array.from(source.matchAll(/^pub fn (\w+)/gm), m => m[1]);
function compile(file, ...options) {
  const result = spawnSync(process.argv[2], [
    "compile", "-std-path", ".", "-target", "wasm-gc", "-no-intermediate-file",
    file, ...options, "-o", "integers.wasm",
  ], { encoding: "utf8" });
  if (result.error) throw result.error;
  return result;
}

const u128 = n => BigInt.asUintN(128, n);
const i128 = n => BigInt.asIntN(128, n);
const u64 = n => BigInt.asUintN(64, n);
const min = -(1n << 127n);
const max = u128(-1n);
const trap = fn => assert.throws(fn, WebAssembly.RuntimeError);

function test(w) {
  const pack = n => w.words(n >> 64n, n);
  const unpack = x => (u64(w.hi(x)) << 64n) | u64(w.lo(x));
  assert.equal(w.folded(), 1);
  assert.equal(w.neg_literal(), -128);
  assert.equal(w.zero(1), 1);
  assert.equal(w.count(-128, 127), 256);
  assert.equal(w.count(126, 127), 2);
  assert.equal(w.count(1, 0), 0);
  assert.equal(w.after(1, 3), 4);
  assert.equal(w.count_u(pack(max - 2n)), 3);
  trap(() => w.div_literal());
  trap(() => w.unused_div(-128, -1));
  trap(() => w.unused_cast(NaN));
  assert.equal(w.unused_cast(0), 0);
  for (const op of [w.div8, w.rem8]) {
    trap(() => op(-128, -1));
    trap(() => op(1, 0));
  }
  for (const op of [w.div, w.rem]) trap(() => op(pack(min), pack(-1n)));
  for (const op of [w.div, w.rem, w.udiv, w.urem]) trap(() => op(pack(1n), pack(0n)));

  for (let n = -128; n <= 127; n++) {
    const x = w.extend(n);
    assert.equal(unpack(x), u128(BigInt(n)));
    assert.equal(w.to_i8(x), n);
    assert.equal(w.packed(n), n);
    assert.equal(w.add8(n, 1), n === 127 ? -128 : n + 1);
    assert.equal(w.neg8(n), (-n << 24) >> 24);
    assert.equal(w.bits8(n), (n & 255).toString(2).replaceAll("0", "").length);
    assert.equal(w.classify8(n), n < -1 ? 1 : n === -1 ? 2 : 3);
  }

  const values = [0n, 1n, 3n, -1n, -6n, -5n, 8n, 9n, (1n << 64n) - 1n,
    1n << 64n, (1n << 64n) + 1n, min, -min - 1n, max];
  for (const value of values) {
    const a = u128(value);
    const x = pack(a);
    assert.equal(unpack(x), a);
    assert.equal(w.to_double(x), Number(a));
    assert.equal(w.sign(x), i128(a) < 0n ? -1 : a === 0n ? 0 : 1);
    assert.equal(w.cmp_top(x), a > -min ? -1 : a === -min ? 0 : 1);
    assert.equal(w.classify(x), i128(a) < -5n ? 1 : i128(a) <= 8n ? 2 : 3);
    assert.equal(w.classify_u(x), a < (1n << 64n) ? 1 : a < -min ? 2 : 3);
    for (const shift of [-1, 0, 1, 63, 64, 65, 127, 128]) {
      const n = BigInt(shift & 127);
      assert.equal(unpack(w.shl(x, shift)), u128(a << n));
      assert.equal(unpack(w.shr(x, shift)), u128(i128(a) >> n));
      assert.equal(unpack(w.ushr(x, shift)), a >> n);
    }
    for (const other of values) {
      const b = u128(other);
      const y = pack(b);
      assert.equal(unpack(w.add(x, y)), u128(a + b));
      assert.equal(unpack(w.sub(x, y)), u128(a - b));
      assert.equal(unpack(w.mul(x, y)), u128(a * b));
      assert.equal(w.lt(x, y), Number(i128(a) < i128(b)));
      assert.equal(w.ult(x, y), Number(a < b));
      if (b === 0n) continue;
      assert.equal(unpack(w.udiv(x, y)), a / b);
      assert.equal(unpack(w.urem(x, y)), a % b);
      if (i128(a) === min && i128(b) === -1n) continue;
      assert.equal(unpack(w.div(x, y)), u128(i128(a) / i128(b)));
      assert.equal(unpack(w.rem(x, y)), u128(i128(a) % i128(b)));
    }
  }
  for (const [input, expected] of [[NaN, 0n], [-1, 0n], [3.7, 3n],
    [2 ** 100, 1n << 100n], [Infinity, max]]) {
    assert.equal(unpack(w.from_double(input)), expected);
  }
}

for (const flags of [[], ["-O0", "-g"]]) {
  const result = compile("integers.mbt", "-w", "@11@12", "-exported_functions",
    names.join(","), ...flags);
  assert.equal(result.status, 0, result.stderr);
  const module = new WebAssembly.Module(readFileSync("integers.wasm"));
  test(new WebAssembly.Instance(module).exports);
}

// The full runtime must also validate in programs with no string literals.
const full = compile("integers.mbt", "-pass-no-shrink-wasm");
assert.equal(full.status, 0, full.stderr);
assert.ok(WebAssembly.validate(readFileSync("integers.wasm")));

for (const [type, expr, error] of [
  ["Int8", "-129", "E4095"], ["Int8", "128", "E4095"],
  ["Int8", "0x7fffffffffffffff", "E4095"],
  ["Int128", min - 1n, "E4095"], ["Int128", -min, "E4095"],
  ["UInt128", -1, "E4095"], ["UInt128", max + 1n, "E4095"],
  ["Int8", "-128 / -1", "E4142"], ["Int8", "-128 % -1", "E4142"],
  ["Int128", min + " / -1", "E4142"], ["Int128", min + " % -1", "E4142"],
  ["UInt128", "1 / 0", "E4142"],
]) {
  writeFileSync("invalid.mbt", `const BAD : ${type} = ${expr}\nfn main {}\n`);
  const result = compile("invalid.mbt", "-w", "-a");
  assert.notEqual(result.status, 0, String(expr));
  assert.ok(result.stderr.includes(error), result.stderr);
}

writeFileSync("invalid.mbt", `
  pub fn partial(x : UInt128) -> Int {
    match x { 0..<${max} => 0 }
  }
  fn main {}
`);
const partial = compile("invalid.mbt", "-w", "@11");
assert.notEqual(partial.status, 0);
assert.match(partial.stderr, /E1011/);
assert.ok(partial.stderr.includes(String(max)), partial.stderr);

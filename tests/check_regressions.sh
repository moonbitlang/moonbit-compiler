#!/bin/sh
# Run after dune build -p moonbit-lang. No core installation is needed.
set -eu
moonc=${1:-_build/install/default/bin/moonc}
work=$(mktemp -d)
trap 'rm -r "${work:?}"' EXIT

check() {
  printf '%s\n' "$1" > "$work/input.mbt"
  "$moonc" check -target wasm-gc -pkg test/regression -no-mi "$work/input.mbt"
}

expect_error() {
  status=0
  check "$1" > "$work/log" 2>&1 || status=$?
  if [ "$status" != 2 ] || ! grep -Fwq "$2" "$work/log"; then
    printf 'Expected %s for %s\n' "$2" "$1" >&2
    cat "$work/log" >&2
    exit 1
  fi
}

check 'pub fn f(x : Int16) -> Int { match x { -32768..=32767 => 1 } }'
check 'pub fn f(x : UInt16) -> Int { match x { 0..=65535 => 1 } }'
check 'pub fn f(x : Int16) -> Int { match x { -32768 => 0; -32767..=32767 => 1 } }'
check 'pub fn f(x : UInt16) -> Int { match x { 0 => 0; 1..=65535 => 1 } }'
expect_error 'pub fn f(x : Int16) -> Int { match x { -32768..=32766 => 1 } }' 'Partial match'
expect_error 'pub fn f(x : UInt16) -> Int { match x { 1..=65535 => 1 } }' 'Partial match'
expect_error 'pub fn f(x : Int) -> Int { match x { 0..=65535 => 1 } }' 'Partial match'
expect_error 'pub fn f() -> UInt16 { 65536 }' 'E4095'

check "pub fn f(c : Char) -> Int { match c { _..='\u{D7FF}' | '\u{E000}'..<_ => 1 } }"
expect_error "pub fn f(c : Char) -> Int { match c { _..='\u{D7FF}' => 1 } }" 'Partial match'
check 'pub fn f() -> Double { 0b1 }'
check 'pub fn f() -> Float { 0o7_1 }'

expect_error 'struct P { x : Int }
struct Q { x : Int }
pub fn f() -> Int { let p = { x: 0 }; p.x }' '[E4034] Multiple possible record types'
expect_error 'pub fn f() -> Unit { for i = 0 { continue 1, 2 } }' \
  'expects 1 argument, but `continue` is supplied with 2 arguments'
expect_error 'pub fn f() -> Unit { for i = 0, j = 0 { continue 1 } }' \
  'expects 2 arguments, but `continue` is supplied with 1 argument'

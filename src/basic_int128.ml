(*
   Copyright (C) 2024 International Digital Economy Academy.
   This program is licensed under the MoonBit Public Source
   License as published by the International Digital Economy Academy,
   either version 1 of the License, or (at your option) any later
   version. This program is distributed in the hope that it will be
   useful, but WITHOUT ANY WARRANTY; without even the implied warranty of
   MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the MoonBit
   Public Source License for more details. You should have received a
   copy of the MoonBit Public Source License along with this program. If
   not, see
   <https://www.moonbitlang.com/licenses/moonbit-public-source-license-v1>.
*)

(* A compact 128-bit integer helper used by the compiler frontend for
   literal parsing, constant folding and diagnostics.  Values are stored
   as an unsigned bit pattern in (hi, lo); signedness is supplied by the
   caller (Int128 vs UInt128). *)

type t = { hi : int64; lo : int64 }

let zero = { hi = 0L; lo = 0L }
let one = { hi = 0L; lo = 1L }

let equal a b = a.hi = b.hi && a.lo = b.lo
let ucompare = Int64.unsigned_compare
let mask32 = 0xffffffffL

let make64 hi lo =
  Int64.logor (Int64.shift_left (Int64.logand hi 0xffffffffL) 32) (Int64.logand lo mask32)

let low32 x = Int64.logand x mask32
let high32 x = Int64.shift_right_logical x 32

let compare_unsigned a b =
  let c = ucompare a.hi b.hi in
  if c <> 0 then c else ucompare a.lo b.lo

let is_negative x = Int64.compare x.hi 0L < 0

let compare_signed a b =
  let c = Int64.compare a.hi b.hi in
  if c <> 0 then c else ucompare a.lo b.lo

let add a b =
  let lo = Int64.add a.lo b.lo in
  let carry = if ucompare lo a.lo < 0 then 1L else 0L in
  let hi = Int64.add (Int64.add a.hi b.hi) carry in
  { hi; lo }

let sub a b =
  let lo = Int64.sub a.lo b.lo in
  let borrow = if ucompare a.lo b.lo < 0 then 1L else 0L in
  let hi = Int64.sub (Int64.sub a.hi b.hi) borrow in
  { hi; lo }

let neg a = sub zero a

let mul_hi64 x y =
  let x0 = low32 x and x1 = high32 x in
  let y0 = low32 y and y1 = high32 y in
  let w0 = Int64.mul x0 y0 in
  let w1 = Int64.mul x1 y0 in
  let w2 = Int64.mul x0 y1 in
  let w3 = Int64.mul x1 y1 in
  let sum_low =
    Int64.add
      (Int64.add (Int64.logand w1 mask32) (Int64.logand w2 mask32))
      (Int64.shift_right_logical w0 32)
  in
  let middle =
    Int64.add
      (Int64.add
         (Int64.shift_right_logical w1 32)
         (Int64.shift_right_logical w2 32))
      (Int64.shift_right_logical sum_low 32)
  in
  Int64.add w3 middle

let mul a b =
  let lo = Int64.mul a.lo b.lo in
  let hi =
    Int64.add
      (Int64.add (mul_hi64 a.lo b.lo) (Int64.mul a.lo b.hi))
      (Int64.mul a.hi b.lo)
  in
  { hi; lo }

let lognot a = { hi = Int64.lognot a.hi; lo = Int64.lognot a.lo }
let logand a b = { hi = Int64.logand a.hi b.hi; lo = Int64.logand a.lo b.lo }
let logor a b = { hi = Int64.logor a.hi b.hi; lo = Int64.logor a.lo b.lo }
let logxor a b = { hi = Int64.logxor a.hi b.hi; lo = Int64.logxor a.lo b.lo }

let shift_left a n =
  let n = n land 127 in
  if n = 0 then a
  else if n < 64 then
    {
      lo = Int64.shift_left a.lo n;
      hi =
        Int64.logor
          (Int64.shift_left a.hi n)
          (Int64.shift_right_logical a.lo (64 - n));
    }
  else { hi = Int64.shift_left a.lo (n - 64); lo = 0L }

let shift_right_logical a n =
  let n = n land 127 in
  if n = 0 then a
  else if n < 64 then
    {
      hi = Int64.shift_right_logical a.hi n;
      lo =
        Int64.logor
          (Int64.shift_right_logical a.lo n)
          (Int64.shift_left a.hi (64 - n));
    }
  else { hi = 0L; lo = Int64.shift_right_logical a.hi (n - 64) }

let shift_right_arithmetic a n =
  let n = n land 127 in
  if n = 0 then a
  else if n < 64 then
    {
      hi = Int64.shift_right a.hi n;
      lo =
        Int64.logor
          (Int64.shift_right_logical a.lo n)
          (Int64.shift_left a.hi (64 - n));
    }
  else
    {
      hi = if is_negative a then -1L else 0L;
      lo = Int64.shift_right a.hi (n - 64);
    }

let get_bit a i =
  if i < 64 then
    if Int64.equal (Int64.logand (Int64.shift_right_logical a.lo i) 1L) 1L
    then true
    else false
  else
    let i = i - 64 in
    if Int64.equal (Int64.logand (Int64.shift_right_logical a.hi i) 1L) 1L
    then true
    else false

let divmod_unsigned a b =
  if equal b zero then None
  else if compare_unsigned a b < 0 then Some (zero, a)
  else
    let q = ref zero in
    let r = ref zero in
    for i = 127 downto 0 do
      r := shift_left !r 1;
      if get_bit a i then r := add !r one;
      if compare_unsigned !r b >= 0 then (
        r := sub !r b;
        q := logor !q (shift_left one i))
    done;
    Some (!q, !r)

let abs a = if is_negative a then neg a else a

let divmod_signed a b =
  if equal b zero then None
  else
    let min_int = { hi = -0x8000000000000000L; lo = 0L } in
    let neg_one = { hi = -1L; lo = -1L } in
    if equal a min_int && equal b neg_one then None
    else
      match divmod_unsigned (abs a) (abs b) with
      | None -> None
      | Some (q, r) ->
          let q = if is_negative a <> is_negative b then neg q else q in
          let r = if is_negative a then neg r else r in
          Some (q, r)

let div_unsigned a b =
  match divmod_unsigned a b with Some (q, _) -> Some q | None -> None

let rem_unsigned a b =
  match divmod_unsigned a b with Some (_, r) -> Some r | None -> None

let div_signed a b =
  match divmod_signed a b with Some (q, _) -> Some q | None -> None

let rem_signed a b =
  match divmod_signed a b with Some (_, r) -> Some r | None -> None

(* Multiplication and addition by small (< 2^30) values, with overflow
   detection for parsing/formatting. *)
let mul_add_small a m d =
  let m = Int64.of_int m and d = Int64.of_int d in
  let l0 = low32 a.lo and l1 = high32 a.lo in
  let h0 = low32 a.hi and h1 = high32 a.hi in
  let p0 = Int64.mul l0 m in
  let r0 = Int64.logand p0 mask32 and c0 = Int64.shift_right_logical p0 32 in
  let p1 = Int64.add (Int64.mul l1 m) c0 in
  let r1 = Int64.logand p1 mask32 and c1 = Int64.shift_right_logical p1 32 in
  let p2 = Int64.add (Int64.mul h0 m) c1 in
  let r2 = Int64.logand p2 mask32 and c2 = Int64.shift_right_logical p2 32 in
  let p3 = Int64.add (Int64.mul h1 m) c2 in
  if ucompare p3 mask32 > 0 then None
  else
    let r3 = Int64.logand p3 mask32 in
    let lo = make64 r1 r0 and hi = make64 r3 r2 in
    let sum_lo = Int64.add lo d in
    let carry = if ucompare sum_lo lo < 0 then 1L else 0L in
    let sum_hi = Int64.add hi carry in
    let overflow = carry = 1L && Int64.equal sum_hi 0L in
    if overflow then None else Some { lo = sum_lo; hi = sum_hi }

let parse_magnitude digits =
  let rec go acc i =
    if i >= Array.length digits then Some acc
    else
      match mul_add_small acc 1_000_000_000 digits.(i) with
      | None -> None
      | Some acc -> go acc (i + 1)
  in
  go zero 0

let limit_signed_pos = { hi = 0x7fffffffffffffffL; lo = -1L }
let limit_signed_neg_mag = { hi = -0x8000000000000000L; lo = 0L }
let limit_unsigned = { hi = -1L; lo = -1L }

let of_string_opt ~signed s =
  match Basic_bigint.of_string_opt s with
  | None -> None
  | Some b ->
      let is_neg =
        match b.sign with Basic_bigint.Neg -> true | Basic_bigint.Pos -> false
      in
      if is_neg && not signed then None
      else (
        match parse_magnitude b.digits with
        | None -> None
        | Some mag ->
            if is_neg then
              if compare_unsigned mag limit_signed_neg_mag > 0 then None
              else Some (neg mag)
            else
              let limit =
                if signed then limit_signed_pos else limit_unsigned
              in
              if compare_unsigned mag limit > 0 then None else Some mag)

let divmod_small a d =
  let d = Int64.of_int d in
  let l0 = low32 a.lo and l1 = high32 a.lo in
  let h0 = low32 a.hi and h1 = high32 a.hi in
  let cur = ref 0L in
  let step limb =
    let v = Int64.add (Int64.shift_left !cur 32) limb in
    let q = Int64.unsigned_div v d in
    cur := Int64.unsigned_rem v d;
    q
  in
  let q3 = step h1 in
  let q2 = step h0 in
  let q1 = step l1 in
  let q0 = step l0 in
  ({ hi = make64 q3 q2; lo = make64 q1 q0 }, Int64.to_int !cur)

let to_string_unsigned a =
  if equal a zero then "0"
  else
    let chunks = ref [] in
    let cur = ref a in
    while not (equal !cur zero) do
      let q, r = divmod_small !cur 1_000_000_000 in
      chunks := r :: !chunks;
      cur := q
    done;
    match !chunks with
    | [] -> "0"
    | first :: rest ->
        let buf = Buffer.create 40 in
        Buffer.add_string buf (Int.to_string first);
        List.iter
          (fun c -> Buffer.add_string buf (Printf.sprintf "%09d" c))
          rest;
        Buffer.contents buf

let to_string ~signed a =
  if signed && is_negative a then "-" ^ to_string_unsigned (neg a)
  else to_string_unsigned a

let of_int64_signed v =
  if Int64.compare v 0L < 0 then { hi = -1L; lo = v } else { hi = 0L; lo = v }

let of_uint64 v = { hi = 0L; lo = v }

let of_int32_signed v =
  of_int64_signed (Int64.of_int32 v)

let to_int64 v = v.lo
let to_int32 v = Int64.to_int32 v.lo

let to_float_unsigned a =
  (* Convert through unsigned 32-bit chunks so that values with the high
     bit set are not treated as negative by the OCaml conversion. *)
  let h1 = Int64.to_float (high32 a.hi) in
  let h0 = Int64.to_float (low32 a.hi) in
  let l1 = Int64.to_float (high32 a.lo) in
  let l0 = Int64.to_float (low32 a.lo) in
  ((h1 *. 4294967296. +. h0) *. 18446744073709551616.)
  +. ((l1 *. 4294967296.) +. l0)

let to_float_signed a =
  if is_negative a then -.to_float_unsigned (neg a)
  else to_float_unsigned a

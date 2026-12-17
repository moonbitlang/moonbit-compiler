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
let limit_signed_pos = { hi = Int64.max_int; lo = -1L }
let limit_signed_neg_mag = { hi = Int64.min_int; lo = 0L }
let limit_unsigned = { hi = -1L; lo = -1L }

let make64 hi lo =
  Int64.logor (Int64.shift_left hi 32) (Int64.logand lo mask32)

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
  let limb = if i < 64 then a.lo else a.hi in
  Int64.logand (Int64.shift_right_logical limb (i land 63)) 1L <> 0L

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
  else if equal a limit_signed_neg_mag && equal b limit_unsigned then None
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

(* Parse directly into four 32-bit limbs. Each carry is smaller than the
   radix, so a 64-bit intermediate suffices even for hexadecimal input. *)
let mul_add_small a radix digit =
  let step limb carry = Int64.add (Int64.mul limb radix) (high32 carry) in
  let p0 = Int64.add (Int64.mul (low32 a.lo) radix) (Int64.of_int digit) in
  let p1 = step (high32 a.lo) p0 in
  let p2 = step (low32 a.hi) p1 in
  let p3 = step (high32 a.hi) p2 in
  if high32 p3 <> 0L then None
  else Some { hi = make64 p3 p2; lo = make64 p1 p0 }

let of_string_opt ~signed s =
  let len = String.length s in
  let negative = len > 0 && s.[0] = '-' in
  let start = if negative || (len > 0 && s.[0] = '+') then 1 else 0 in
  let radix, start =
    if start + 1 < len && s.[start] = '0' then
      match s.[start + 1] with
      | 'x' | 'X' -> (16, start + 2)
      | 'o' | 'O' -> (8, start + 2)
      | 'b' | 'B' -> (2, start + 2)
      | _ -> (10, start)
    else (10, start)
  in
  let limit =
    if not signed then limit_unsigned
    else if negative then limit_signed_neg_mag
    else limit_signed_pos
  in
  let rec parse i acc =
    if i = len then
      if compare_unsigned acc limit > 0 then None
      else Some (if negative then neg acc else acc)
    else if s.[i] = '_' && i > start then parse (i + 1) acc
    else
      let digit =
        match s.[i] with
        | '0' .. '9' as c -> Char.code c - Char.code '0'
        | 'a' .. 'f' as c -> Char.code c - Char.code 'a' + 10
        | 'A' .. 'F' as c -> Char.code c - Char.code 'A' + 10
        | _ -> radix
      in
      if digit >= radix then None
      else
        match mul_add_small acc (Int64.of_int radix) digit with
        | None -> None
        | Some acc -> parse (i + 1) acc
  in
  if start = len || (negative && not signed) then None else parse start zero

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

let to_int32 v = Int64.to_int32 v.lo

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

(* Runtime helpers for the 128-bit integer types.  An Int128/UInt128 value
   is represented as a GC struct with two immutable i64 fields:
   field 0 = low 64 bits, field 1 = high 64 bits. *)

module Ast = Dwarfsm_ast
module W = Wasmlinear_constr
module Ltype = Ltype_gc
module Tid = Basic_ty_ident

let tid = Ltype.tid_int128
let vt_i32 = Ast.Numtype I32
let vt_i64 = Ast.Numtype I64
let vt_f32 = Ast.Numtype F32
let vt_f64 = Ast.Numtype F64
let vt_ref = Wasmgc_constr.ref_ ~id:tid ()

let nm s = "$" ^ s
let ( @> ) = W.( @> )
let lg s = [ W.local_get (nm s) ]
let ls s = [ W.local_set (nm s) ]
let lt s = [ W.local_tee (nm s) ]
let br_if lbl = [ Ast.Br_if (W.labelidx lbl) ]
let loop lbl body = [ W.loop ~label_:lbl body ]
let i32 c = [ W.int_const c ]
let i64 c = [ W.i64_const c ]
let f32 c = [ W.f32_const c ]
let f64 c = [ W.f64_const c ]
let call s = [ W.call (nm s) ]
let instr x = [ x ]
let p32 s = Wasmgc_constr.param_ ~id:(nm s) vt_i32
let p64 s = Wasmgc_constr.param_ ~id:(nm s) vt_i64
let pf64 s = Wasmgc_constr.param_ ~id:(nm s) vt_f64
let pref s = Wasmgc_constr.param_ ~id:(nm s) vt_ref
let l32 s = Wasmgc_constr.param_ ~id:(nm s) vt_i32
let l64 s = Wasmgc_constr.param_ ~id:(nm s) vt_i64
let lf64 s = Wasmgc_constr.param_ ~id:(nm s) vt_f64
let lref s = Wasmgc_constr.param_ ~id:(nm s) vt_ref
let fn name ~params ~results ~locals body =
  W.func ~name_:(nm name) ~params ~results ~locals body
let lo x = lg x @> [ Wasmgc_constr.struct_get tid 0 ]
let hi x = lg x @> [ Wasmgc_constr.struct_get tid 1 ]
let mkx lo hi = lo @> hi @> [ Wasmgc_constr.struct_new tid ]
let is_neg x = hi x @> i64 0L @> [ Ast.I64_lt_s ]

(* ---- arithmetic ---- *)

let add_fn =
  fn "moonbit.int128.add" ~params:[ pref "a"; pref "b" ]
    ~results:[ vt_ref ]
    ~locals:
      [ l64 "alo"; l64 "ahi"; l64 "blo"; l64 "bhi"; l64 "lo"; l64 "hi";
        l64 "carry" ]
    ((lo "a" @> ls "alo") @> (hi "a" @> ls "ahi") @> (lo "b" @> ls "blo")
    @> (hi "b" @> ls "bhi")
    @> (lg "alo" @> lg "blo" @> instr Ast.I64_add @> ls "lo")
    @> (lg "lo" @> lg "alo"
        @> instr (Ast.I64_lt_u)
        @> instr Ast.I64_extend_i32_u @> ls "carry")
    @> (lg "ahi" @> lg "bhi" @> instr Ast.I64_add @> lg "carry"
        @> instr Ast.I64_add @> ls "hi")
    @> mkx (lg "lo") (lg "hi"))

let sub_fn =
  fn "moonbit.int128.sub" ~params:[ pref "a"; pref "b" ]
    ~results:[ vt_ref ]
    ~locals:
      [ l64 "alo"; l64 "ahi"; l64 "blo"; l64 "bhi"; l64 "lo"; l64 "hi";
        l64 "borrow" ]
    ((lo "a" @> ls "alo") @> (hi "a" @> ls "ahi") @> (lo "b" @> ls "blo")
    @> (hi "b" @> ls "bhi")
    @> (lg "alo" @> lg "blo" @> instr Ast.I64_sub @> ls "lo")
    @> (lg "alo" @> lg "blo" @> instr Ast.I64_lt_u
        @> instr Ast.I64_extend_i32_u @> ls "borrow")
    @> (lg "ahi" @> lg "bhi" @> instr Ast.I64_sub @> lg "borrow"
        @> instr Ast.I64_sub @> ls "hi")
    @> mkx (lg "lo") (lg "hi"))

let neg_fn =
  fn "moonbit.int128.neg" ~params:[ pref "a" ] ~results:[ vt_ref ]
    ~locals:[ l64 "lo"; l64 "hi"; l64 "borrow" ]
    ((i64 0L @> lo "a" @> instr Ast.I64_sub @> ls "lo")
    @> (lo "a" @> i64 0L @> instr Ast.I64_eq @> instr Ast.I32_eqz
        @> instr Ast.I64_extend_i32_u @> ls "borrow")
    @> (i64 0L @> hi "a" @> instr Ast.I64_sub @> lg "borrow"
        @> instr Ast.I64_sub @> ls "hi")
    @> mkx (lg "lo") (lg "hi"))

let mulhi_fn =
  fn "moonbit.int128.mulhi" ~params:[ p64 "x"; p64 "y" ]
    ~results:[ vt_i64 ]
    ~locals:
      [ l64 "x0"; l64 "x1"; l64 "y0"; l64 "y1"; l64 "w0"; l64 "w1";
        l64 "w2"; l64 "w3"; l64 "sum_low" ]
    ((lg "x" @> i64 0xffffffffL @> instr Ast.I64_and @> ls "x0")
    @> (lg "x" @> i64 32L @> instr Ast.I64_shr_u @> ls "x1")
    @> (lg "y" @> i64 0xffffffffL @> instr Ast.I64_and @> ls "y0")
    @> (lg "y" @> i64 32L @> instr Ast.I64_shr_u @> ls "y1")
    @> (lg "x0" @> lg "y0" @> instr Ast.I64_mul @> ls "w0")
    @> (lg "x1" @> lg "y0" @> instr Ast.I64_mul @> ls "w1")
    @> (lg "x0" @> lg "y1" @> instr Ast.I64_mul @> ls "w2")
    @> (lg "x1" @> lg "y1" @> instr Ast.I64_mul @> ls "w3")
    @> (lg "w1" @> i64 0xffffffffL @> instr Ast.I64_and @> lg "w2"
        @> i64 0xffffffffL @> instr Ast.I64_and @> instr Ast.I64_add
        @> lg "w0" @> i64 32L @> instr Ast.I64_shr_u @> instr Ast.I64_add
        @> ls "sum_low")
    @> (lg "w1" @> i64 32L @> instr Ast.I64_shr_u @> lg "w2" @> i64 32L
        @> instr Ast.I64_shr_u @> instr Ast.I64_add @> lg "sum_low"
        @> i64 32L @> instr Ast.I64_shr_u @> instr Ast.I64_add @> lg "w3"
        @> instr Ast.I64_add))

let mul_fn =
  fn "moonbit.int128.mul" ~params:[ pref "a"; pref "b" ]
    ~results:[ vt_ref ]
    ~locals:[ l64 "lo"; l64 "hi"; l64 "tmp" ]
    ((lo "a" @> lo "b" @> instr Ast.I64_mul @> ls "lo")
    @> (lo "a" @> lo "b" @> call "moonbit.int128.mulhi" @> ls "hi")
    @> (lo "a" @> hi "b" @> instr Ast.I64_mul @> ls "tmp")
    @> (lg "hi" @> lg "tmp" @> instr Ast.I64_add @> ls "hi")
    @> (hi "a" @> lo "b" @> instr Ast.I64_mul @> ls "tmp")
    @> (lg "hi" @> lg "tmp" @> instr Ast.I64_add @> ls "hi")
    @> mkx (lg "lo") (lg "hi"))

(* ---- bitwise ---- *)

let bin_bitwise name instr_ =
  fn name ~params:[ pref "a"; pref "b" ] ~results:[ vt_ref ] ~locals:[]
    (lo "a" @> lo "b" @> instr instr_ @> hi "a" @> hi "b" @> instr instr_
   @> instr (Wasmgc_constr.struct_new tid))

let and_fn = bin_bitwise "moonbit.int128.and" Ast.I64_and
let or_fn = bin_bitwise "moonbit.int128.or" Ast.I64_or
let xor_fn = bin_bitwise "moonbit.int128.xor" Ast.I64_xor

let not_fn =
  fn "moonbit.int128.not" ~params:[ pref "a" ] ~results:[ vt_ref ] ~locals:[]
    (lo "a" @> i64 (-1L) @> instr Ast.I64_xor @> hi "a" @> i64 (-1L)
   @> instr Ast.I64_xor @> instr (Wasmgc_constr.struct_new tid))

(* ---- 8-bit helpers ---- *)

let int8_clz_fn =
  fn "moonbit.int8.clz" ~params:[ p32 "x" ] ~results:[ vt_i32 ]
    ~locals:[ l32 "v" ]
    ((lg "x" @> i32 255 @> instr Ast.I32_and @> ls "v")
    @> (lg "v" @> instr Ast.I32_eqz
        @> W.if_ ~result_ty:[ vt_i32 ]
             ~then_:(i32 8)
             ~else_:
               (lg "v" @> i32 24 @> instr Ast.I32_shl @> instr Ast.I32_clz)
             ()))

let int8_ctz_fn =
  fn "moonbit.int8.ctz" ~params:[ p32 "x" ] ~results:[ vt_i32 ]
    ~locals:[ l32 "v" ]
    ((lg "x" @> i32 255 @> instr Ast.I32_and @> ls "v")
    @> (lg "v" @> instr Ast.I32_eqz
        @> W.if_ ~result_ty:[ vt_i32 ] ~then_:(i32 8)
             ~else_:(lg "v" @> instr Ast.I32_ctz)
             ()))

let int8_popcnt_fn =
  fn "moonbit.int8.popcnt" ~params:[ p32 "x" ] ~results:[ vt_i32 ] ~locals:[]
    (lg "x" @> i32 255 @> instr Ast.I32_and @> instr Ast.I32_popcnt)

let int8_div_fn =
  fn "moonbit.int8.div" ~params:[ p32 "a"; p32 "b" ] ~results:[ vt_i32 ]
    ~locals:[]
    ((lg "a" @> i32 (-128) @> instr Ast.I32_eq @> lg "b" @> i32 (-1)
      @> instr Ast.I32_eq @> instr Ast.I32_and
      @> W.if_ ~result_ty:[] ~then_:[ Ast.Unreachable ] ~else_:[] ())
    @> lg "a" @> lg "b" @> instr Ast.I32_div_s
    @> instr Ast.I32_extend_8_s)

(* ---- shifts ---- *)

let shl_fn =
  fn "moonbit.int128.shl" ~params:[ pref "a"; p32 "n" ] ~results:[ vt_ref ]
    ~locals:[ l64 "lo"; l64 "hi"; l64 "amt" ]
    (lg "n" @> i32 127 @> instr Ast.I32_and @> lt "n"
    @> instr Ast.I32_eqz
    @> W.if_ ~result_ty:[ vt_ref ] ~then_:(lg "a")
         ~else_:
           ((lg "n" @> instr Ast.I64_extend_i32_u @> ls "amt")
           @> (lg "n" @> i32 64 @> instr Ast.I32_lt_s
               @> W.if_ ~result_ty:[ vt_ref ]
                    ~then_:
                      ((lo "a" @> lg "amt" @> instr Ast.I64_shl @> ls "lo")
                      @> (hi "a" @> lg "amt" @> instr Ast.I64_shl @> lo "a"
                          @> i64 64L @> lg "amt" @> instr Ast.I64_sub
                          @> instr Ast.I64_shr_u @> instr Ast.I64_or
                          @> ls "hi")
                      @> mkx (lg "lo") (lg "hi"))
                    ~else_:
                      ((i64 0L @> ls "lo")
                      @> (lo "a" @> lg "amt" @> i64 64L @> instr Ast.I64_sub
                          @> instr Ast.I64_shl @> ls "hi")
                      @> mkx (lg "lo") (lg "hi"))
                    ()))
         ())

let shr_u_fn =
  fn "moonbit.int128.shr_u" ~params:[ pref "a"; p32 "n" ]
    ~results:[ vt_ref ]
    ~locals:[ l64 "lo"; l64 "hi"; l64 "amt" ]
    (lg "n" @> i32 127 @> instr Ast.I32_and @> lt "n"
    @> instr Ast.I32_eqz
    @> W.if_ ~result_ty:[ vt_ref ] ~then_:(lg "a")
         ~else_:
           ((lg "n" @> instr Ast.I64_extend_i32_u @> ls "amt")
           @> (lg "n" @> i32 64 @> instr Ast.I32_lt_s
               @> W.if_ ~result_ty:[ vt_ref ]
                    ~then_:
                      ((hi "a" @> lg "amt" @> instr Ast.I64_shr_u @> ls "hi")
                      @> (lo "a" @> lg "amt" @> instr Ast.I64_shr_u @> hi "a"
                          @> i64 64L @> lg "amt" @> instr Ast.I64_sub
                          @> instr Ast.I64_shl @> instr Ast.I64_or
                          @> ls "lo")
                      @> mkx (lg "lo") (lg "hi"))
                    ~else_:
                      ((i64 0L @> ls "hi")
                      @> (hi "a" @> lg "amt" @> i64 64L @> instr Ast.I64_sub
                          @> instr Ast.I64_shr_u @> ls "lo")
                      @> mkx (lg "lo") (lg "hi"))
                    ()))
         ())

let shr_s_fn =
  fn "moonbit.int128.shr_s" ~params:[ pref "a"; p32 "n" ]
    ~results:[ vt_ref ]
    ~locals:[ l64 "lo"; l64 "hi"; l64 "amt" ]
    (lg "n" @> i32 127 @> instr Ast.I32_and @> lt "n"
    @> instr Ast.I32_eqz
    @> W.if_ ~result_ty:[ vt_ref ] ~then_:(lg "a")
         ~else_:
           ((lg "n" @> instr Ast.I64_extend_i32_u @> ls "amt")
           @> (lg "n" @> i32 64 @> instr Ast.I32_lt_s
               @> W.if_ ~result_ty:[ vt_ref ]
                    ~then_:
                      ((hi "a" @> lg "amt" @> instr Ast.I64_shr_s @> ls "hi")
                      @> (lo "a" @> lg "amt" @> instr Ast.I64_shr_u @> hi "a"
                          @> i64 64L @> lg "amt" @> instr Ast.I64_sub
                          @> instr Ast.I64_shl @> instr Ast.I64_or
                          @> ls "lo")
                      @> mkx (lg "lo") (lg "hi"))
                    ~else_:
                      ((hi "a" @> i64 63L @> instr Ast.I64_shr_s @> ls "hi")
                      @> (hi "a" @> lg "amt" @> i64 64L @> instr Ast.I64_sub
                          @> instr Ast.I64_shr_s @> ls "lo")
                      @> mkx (lg "lo") (lg "hi"))
                    ()))
         ())

(* ---- comparisons ---- *)

let eq_fn =
  fn "moonbit.int128.eq" ~params:[ pref "a"; pref "b" ]
    ~results:[ vt_i32 ] ~locals:[]
    (lo "a" @> lo "b" @> instr Ast.I64_eq @> hi "a" @> hi "b"
   @> instr Ast.I64_eq @> instr Ast.I32_and)

let ne_fn =
  fn "moonbit.int128.ne" ~params:[ pref "a"; pref "b" ]
    ~results:[ vt_i32 ] ~locals:[]
    (lo "a" @> lo "b" @> instr Ast.I64_ne @> hi "a" @> hi "b"
   @> instr Ast.I64_ne @> instr Ast.I32_or)

let cmp_fn name hi_op lo_op =
  fn name ~params:[ pref "a"; pref "b" ] ~results:[ vt_i32 ] ~locals:[]
    (hi "a" @> hi "b" @> instr hi_op @> hi "a" @> hi "b"
   @> instr Ast.I64_eq @> lo "a" @> lo "b" @> instr lo_op
   @> instr Ast.I32_and @> instr Ast.I32_or)

let lt_u_fn = cmp_fn "moonbit.int128.lt_u" Ast.I64_lt_u Ast.I64_lt_u
let le_u_fn = cmp_fn "moonbit.int128.le_u" Ast.I64_lt_u Ast.I64_le_u
let lt_s_fn = cmp_fn "moonbit.int128.lt_s" Ast.I64_lt_s Ast.I64_lt_u
let le_s_fn = cmp_fn "moonbit.int128.le_s" Ast.I64_lt_s Ast.I64_le_u

(* swapped variants *)
let cmp_swap name hi_op lo_op =
  fn name ~params:[ pref "b"; pref "a" ] ~results:[ vt_i32 ] ~locals:[]
    (hi "a" @> hi "b" @> instr hi_op @> hi "a" @> hi "b"
   @> instr Ast.I64_eq @> lo "a" @> lo "b" @> instr lo_op
   @> instr Ast.I32_and @> instr Ast.I32_or)

let gt_u_fn = cmp_fn "moonbit.int128.gt_u" Ast.I64_gt_u Ast.I64_gt_u
let ge_u_fn = cmp_fn "moonbit.int128.ge_u" Ast.I64_gt_u Ast.I64_ge_u
let gt_s_fn = cmp_fn "moonbit.int128.gt_s" Ast.I64_gt_s Ast.I64_gt_u
let ge_s_fn = cmp_fn "moonbit.int128.ge_s" Ast.I64_gt_s Ast.I64_ge_u

let compare_u_fn =
  fn "moonbit.int128.compare_u" ~params:[ pref "a"; pref "b" ]
    ~results:[ vt_i32 ] ~locals:[]
    (hi "a" @> hi "b" @> instr Ast.I64_ne
    @> W.if_ ~result_ty:[ vt_i32 ]
         ~then_:
           (hi "a" @> hi "b" @> instr Ast.I64_lt_u
           @> W.if_ ~result_ty:[ vt_i32 ] ~then_:(i32 (-1)) ~else_:(i32 1) ())
         ~else_:
           (lo "a" @> lo "b" @> instr Ast.I64_ne
           @> W.if_ ~result_ty:[ vt_i32 ]
                ~then_:
                  (lo "a" @> lo "b" @> instr Ast.I64_lt_u
                  @> W.if_ ~result_ty:[ vt_i32 ] ~then_:(i32 (-1))
                       ~else_:(i32 1) ())
                ~else_:(i32 0) ())
         ())

let compare_s_fn =
  fn "moonbit.int128.compare_s" ~params:[ pref "a"; pref "b" ]
    ~results:[ vt_i32 ] ~locals:[]
    (hi "a" @> hi "b" @> instr Ast.I64_ne
    @> W.if_ ~result_ty:[ vt_i32 ]
         ~then_:
           (hi "a" @> hi "b" @> instr Ast.I64_lt_s
           @> W.if_ ~result_ty:[ vt_i32 ] ~then_:(i32 (-1)) ~else_:(i32 1) ())
         ~else_:
           (lo "a" @> lo "b" @> instr Ast.I64_ne
           @> W.if_ ~result_ty:[ vt_i32 ]
                ~then_:
                  (lo "a" @> lo "b" @> instr Ast.I64_lt_u
                  @> W.if_ ~result_ty:[ vt_i32 ] ~then_:(i32 (-1))
                       ~else_:(i32 1) ())
                ~else_:(i32 0) ())
         ())

let clz_fn =
  fn "moonbit.int128.clz" ~params:[ pref "a" ] ~results:[ vt_i32 ] ~locals:[]
    (hi "a" @> i64 0L @> instr Ast.I64_eq
    @> W.if_ ~result_ty:[ vt_i32 ]
         ~then_:
           (lo "a" @> instr Ast.I64_clz @> instr Ast.I32_wrap_i64 @> i32 64
           @> instr Ast.I32_add)
         ~else_:(hi "a" @> instr Ast.I64_clz @> instr Ast.I32_wrap_i64)
         ())

let ctz_fn =
  fn "moonbit.int128.ctz" ~params:[ pref "a" ] ~results:[ vt_i32 ] ~locals:[]
    (lo "a" @> i64 0L @> instr Ast.I64_eq
    @> W.if_ ~result_ty:[ vt_i32 ]
         ~then_:
           (hi "a" @> instr Ast.I64_ctz @> instr Ast.I32_wrap_i64 @> i32 64
           @> instr Ast.I32_add)
         ~else_:(lo "a" @> instr Ast.I64_ctz @> instr Ast.I32_wrap_i64)
         ())

let popcnt_fn =
  fn "moonbit.int128.popcnt" ~params:[ pref "a" ] ~results:[ vt_i32 ]
    ~locals:[]
    (lo "a" @> instr Ast.I64_popcnt @> hi "a" @> instr Ast.I64_popcnt
   @> instr Ast.I64_add @> instr Ast.I32_wrap_i64)

(* ---- division and remainder ---- *)

let divmod_u name ~want_rem =
  fn name ~params:[ pref "a"; pref "b" ] ~results:[ vt_ref ]
    ~locals:
      [ l64 "alo"; l64 "ahi"; l64 "dlo"; l64 "dhi"; l64 "qlo"; l64 "qhi";
        l64 "rlo"; l64 "rhi"; l64 "bit"; l64 "borrow"; l32 "count";
        l32 "carry"; l32 "cond" ]
    (let loop_body =
       (lg "ahi" @> i64 63L @> instr Ast.I64_shr_u @> ls "bit")
       @> (lg "ahi" @> i64 1L @> instr Ast.I64_shl @> lg "alo"
           @> i64 63L @> instr Ast.I64_shr_u @> instr Ast.I64_or
           @> ls "ahi")
       @> (lg "alo" @> i64 1L @> instr Ast.I64_shl @> ls "alo")
       @> (lg "rhi" @> i64 63L @> instr Ast.I64_shr_u
           @> instr Ast.I32_wrap_i64 @> ls "carry")
       @> (lg "rhi" @> i64 1L @> instr Ast.I64_shl @> lg "rlo"
           @> i64 63L @> instr Ast.I64_shr_u @> instr Ast.I64_or
           @> ls "rhi")
       @> (lg "rlo" @> i64 1L @> instr Ast.I64_shl @> lg "bit"
           @> instr Ast.I64_or @> ls "rlo")
       @> (lg "carry" @> lg "rhi" @> lg "dhi" @> instr Ast.I64_gt_u
           @> lg "rhi" @> lg "dhi" @> instr Ast.I64_eq @> lg "rlo"
           @> lg "dlo" @> instr Ast.I64_ge_u @> instr Ast.I32_and
           @> instr Ast.I32_or @> instr Ast.I32_or @> ls "cond")
       @> (lg "qhi" @> i64 1L @> instr Ast.I64_shl @> lg "qlo"
           @> i64 63L @> instr Ast.I64_shr_u @> instr Ast.I64_or
           @> ls "qhi")
       @> (lg "qlo" @> i64 1L @> instr Ast.I64_shl @> ls "qlo")
       @> lg "cond"
       @> W.if_ ~result_ty:[]
            ~then_:
              ((lg "rlo" @> lg "dlo" @> instr Ast.I64_lt_u
                @> instr Ast.I64_extend_i32_u @> ls "borrow")
              @> (lg "rlo" @> lg "dlo" @> instr Ast.I64_sub @> ls "rlo")
              @> (lg "rhi" @> lg "dhi" @> instr Ast.I64_sub @> lg "borrow"
                  @> instr Ast.I64_sub @> ls "rhi")
              @> (lg "qlo" @> i64 1L @> instr Ast.I64_or @> ls "qlo"))
            ~else_:[] ()
       @> (lg "count" @> i32 1 @> instr Ast.I32_sub @> lt "count"
           @> br_if "$loop")
     in
     (lo "b" @> i64 0L @> instr Ast.I64_eq @> hi "b" @> i64 0L
     @> instr Ast.I64_eq @> instr Ast.I32_and
     @> W.if_ ~result_ty:[] ~then_:[ Ast.Unreachable ] ~else_:[] ())
     @> (lo "a" @> ls "alo") @> (hi "a" @> ls "ahi")
     @> (lo "b" @> ls "dlo") @> (hi "b" @> ls "dhi")
     @> (i64 0L @> ls "qlo") @> (i64 0L @> ls "qhi")
     @> (i64 0L @> ls "rlo") @> (i64 0L @> ls "rhi")
     @> (i32 128 @> ls "count")
     @> loop "$loop" loop_body
     @> if want_rem then mkx (lg "rlo") (lg "rhi")
        else mkx (lg "qlo") (lg "qhi"))

let div_u_fn = divmod_u "moonbit.int128.div_u" ~want_rem:false
let rem_u_fn = divmod_u "moonbit.int128.rem_u" ~want_rem:true

let div_s_fn =
  fn "moonbit.int128.div_s" ~params:[ pref "a"; pref "b" ]
    ~results:[ vt_ref ]
    ~locals:[ lref "aa"; lref "bb"; lref "q"; l32 "sign" ]
    ((lo "a" @> i64 0L @> instr Ast.I64_eq @> hi "a"
      @> i64 (-0x8000000000000000L)
      @> instr Ast.I64_eq @> instr Ast.I32_and @> lo "b" @> i64 (-1L)
      @> instr Ast.I64_eq @> hi "b" @> i64 (-1L) @> instr Ast.I64_eq
      @> instr Ast.I32_and @> instr Ast.I32_and
      @> W.if_ ~result_ty:[] ~then_:[ Ast.Unreachable ] ~else_:[] ())
    @> (is_neg "a" @> is_neg "b" @> instr Ast.I32_xor @> ls "sign")
    @> (is_neg "a"
        @> W.if_ ~result_ty:[ vt_ref ]
             ~then_:(lg "a" @> call "moonbit.int128.neg")
             ~else_:(lg "a") () @> ls "aa")
    @> (is_neg "b"
        @> W.if_ ~result_ty:[ vt_ref ]
             ~then_:(lg "b" @> call "moonbit.int128.neg")
             ~else_:(lg "b") () @> ls "bb")
    @> (lg "aa" @> lg "bb" @> call "moonbit.int128.div_u" @> ls "q")
    @> (lg "sign"
        @> W.if_ ~result_ty:[ vt_ref ]
             ~then_:(lg "q" @> call "moonbit.int128.neg")
             ~else_:(lg "q") ()))

let rem_s_fn =
  fn "moonbit.int128.rem_s" ~params:[ pref "a"; pref "b" ]
    ~results:[ vt_ref ] ~locals:[ lref "aa"; lref "bb"; lref "r" ]
    ((is_neg "a"
     @> W.if_ ~result_ty:[ vt_ref ]
          ~then_:(lg "a" @> call "moonbit.int128.neg")
          ~else_:(lg "a") () @> ls "aa")
    @> (is_neg "b"
        @> W.if_ ~result_ty:[ vt_ref ]
             ~then_:(lg "b" @> call "moonbit.int128.neg")
             ~else_:(lg "b") () @> ls "bb")
    @> (lg "aa" @> lg "bb" @> call "moonbit.int128.rem_u" @> ls "r")
    @> (is_neg "a"
        @> W.if_ ~result_ty:[ vt_ref ]
             ~then_:(lg "r" @> call "moonbit.int128.neg")
             ~else_:(lg "r") ()))

(* ---- conversions ---- *)

let from_i32_s_fn =
  fn "moonbit.int128.from_i32_s" ~params:[ p32 "x" ] ~results:[ vt_ref ]
    ~locals:[ l64 "lo" ]
    ((lg "x" @> instr Ast.I64_extend_i32_s @> ls "lo")
    @> lg "lo" @> lg "lo" @> i64 63L @> instr Ast.I64_shr_s
    @> instr (Wasmgc_constr.struct_new tid))

let from_i32_u_fn =
  fn "moonbit.int128.from_i32_u" ~params:[ p32 "x" ] ~results:[ vt_ref ]
    ~locals:[]
    (lg "x" @> instr Ast.I64_extend_i32_u @> i64 0L
   @> instr (Wasmgc_constr.struct_new tid))

let from_i64_s_fn =
  fn "moonbit.int128.from_i64_s" ~params:[ p64 "x" ] ~results:[ vt_ref ]
    ~locals:[]
    (lg "x" @> lg "x" @> i64 63L @> instr Ast.I64_shr_s
   @> instr (Wasmgc_constr.struct_new tid))

let from_i64_u_fn =
  fn "moonbit.int128.from_i64_u" ~params:[ p64 "x" ] ~results:[ vt_ref ]
    ~locals:[]
    (lg "x" @> i64 0L @> instr (Wasmgc_constr.struct_new tid))

let to_i32_fn =
  fn "moonbit.int128.to_i32" ~params:[ pref "a" ] ~results:[ vt_i32 ]
    ~locals:[] (lo "a" @> instr Ast.I32_wrap_i64)

let to_i64_fn =
  fn "moonbit.int128.to_i64" ~params:[ pref "a" ] ~results:[ vt_i64 ]
    ~locals:[] (lo "a")

let to_f64_u_fn =
  fn "moonbit.int128.to_f64_u" ~params:[ pref "a" ] ~results:[ vt_f64 ]
    ~locals:
      [ l64 "hi"; l64 "lo"; lref "n"; l64 "n_hi"; l64 "n_lo"; l64 "top";
        l64 "bits"; l32 "l"; l32 "exp"; l32 "guard"; l32 "sticky" ]
    ((lo "a" @> ls "lo") @> (hi "a" @> ls "hi")
    @> (lg "hi" @> i64 0L @> instr Ast.I64_eq @> lg "lo" @> i64 0L
        @> instr Ast.I64_eq @> instr Ast.I32_and
        @> W.if_ ~result_ty:[ vt_f64 ] ~then_:(f64 0.0)
             ~else_:
               ((lg "a" @> call "moonbit.int128.clz" @> ls "l")
               @> (lg "a" @> lg "l" @> call "moonbit.int128.shl" @> ls "n")
               @> (lo "n" @> ls "n_lo") @> (hi "n" @> ls "n_hi")
               @> (lg "n_hi" @> i64 11L @> instr Ast.I64_shr_u @> ls "top")
               @> (lg "n_hi" @> i64 10L @> instr Ast.I64_shr_u @> i64 1L
                   @> instr Ast.I64_and @> instr Ast.I32_wrap_i64
                   @> ls "guard")
               @> (lg "n_hi" @> i64 0x3ffL @> instr Ast.I64_and @> i64 0L
                   @> instr Ast.I64_ne @> lg "n_lo" @> i64 0L
                   @> instr Ast.I64_ne @> instr Ast.I32_or @> ls "sticky")
               @> (lg "guard" @> lg "sticky" @> lg "top" @> i64 1L
                   @> instr Ast.I64_and @> i64 0L @> instr Ast.I64_ne
                   @> instr Ast.I32_or @> instr Ast.I32_and
                   @> W.if_ ~result_ty:[ vt_i64 ]
                        ~then_:(lg "top" @> i64 1L @> instr Ast.I64_add)
                        ~else_:(lg "top") ()
                   @> ls "top")
               @> (i32 1150 @> lg "l" @> instr Ast.I32_sub @> ls "exp")
               @> (lg "top" @> i64 0x20000000000000L @> instr Ast.I64_eq
                   @> W.if_ ~result_ty:[]
                        ~then_:
                          ((lg "top" @> i64 1L @> instr Ast.I64_shr_u
                           @> ls "top")
                          @> (lg "exp" @> i32 1 @> instr Ast.I32_add
                              @> ls "exp"))
                        ~else_:[] ())
               @> (lg "exp" @> instr Ast.I64_extend_i32_u @> i64 52L
                   @> instr Ast.I64_shl @> lg "top"
                   @> i64 0xfffffffffffffL @> instr Ast.I64_and
                   @> instr Ast.I64_or @> ls "bits")
               @> (lg "bits" @> instr Ast.F64_reinterpret_i64))
             ()))

let to_f64_s_fn =
  fn "moonbit.int128.to_f64_s" ~params:[ pref "a" ] ~results:[ vt_f64 ]
    ~locals:[]
    (is_neg "a"
    @> W.if_ ~result_ty:[ vt_f64 ]
         ~then_:
           (lg "a" @> call "moonbit.int128.neg"
           @> call "moonbit.int128.to_f64_u" @> f64 (-1.0) @> instr Ast.F64_mul)
         ~else_:(lg "a" @> call "moonbit.int128.to_f64_u") ())

let to_f32_u_fn =
  fn "moonbit.int128.to_f32_u" ~params:[ pref "a" ] ~results:[ vt_f32 ]
    ~locals:
      [ l64 "hi"; l64 "lo"; lref "n"; l64 "n_hi"; l64 "n_lo"; l64 "top";
        l32 "l"; l32 "exp"; l32 "guard"; l32 "sticky" ]
    ((lo "a" @> ls "lo") @> (hi "a" @> ls "hi")
    @> (lg "hi" @> i64 0L @> instr Ast.I64_eq @> lg "lo" @> i64 0L
        @> instr Ast.I64_eq @> instr Ast.I32_and
        @> W.if_ ~result_ty:[ vt_f32 ] ~then_:(f32 0.0)
             ~else_:
               ((lg "a" @> call "moonbit.int128.clz" @> ls "l")
               @> (lg "a" @> lg "l" @> call "moonbit.int128.shl" @> ls "n")
               @> (lo "n" @> ls "n_lo") @> (hi "n" @> ls "n_hi")
               @> (lg "n_hi" @> i64 40L @> instr Ast.I64_shr_u @> ls "top")
               @> (lg "n_hi" @> i64 39L @> instr Ast.I64_shr_u @> i64 1L
                   @> instr Ast.I64_and @> instr Ast.I32_wrap_i64
                   @> ls "guard")
               @> (lg "n_hi" @> i64 0x7fffffffffL @> instr Ast.I64_and
                   @> i64 0L @> instr Ast.I64_ne @> lg "n_lo" @> i64 0L
                   @> instr Ast.I64_ne @> instr Ast.I32_or @> ls "sticky")
               @> (lg "guard" @> lg "sticky" @> lg "top" @> i64 1L
                   @> instr Ast.I64_and @> i64 0L @> instr Ast.I64_ne
                   @> instr Ast.I32_or @> instr Ast.I32_and
                   @> W.if_ ~result_ty:[ vt_i64 ]
                        ~then_:(lg "top" @> i64 1L @> instr Ast.I64_add)
                        ~else_:(lg "top") ()
                   @> ls "top")
               @> (i32 254 @> lg "l" @> instr Ast.I32_sub @> ls "exp")
               @> (lg "top" @> i64 0x1000000L @> instr Ast.I64_eq
                   @> W.if_ ~result_ty:[]
                        ~then_:
                          ((lg "top" @> i64 1L @> instr Ast.I64_shr_u
                           @> ls "top")
                          @> (lg "exp" @> i32 1 @> instr Ast.I32_add
                              @> ls "exp"))
                        ~else_:[] ())
               @> (lg "exp" @> i32 23 @> instr Ast.I32_shl
                   @> lg "top" @> instr Ast.I32_wrap_i64
                   @> i32 0x7fffff @> instr Ast.I32_and
                   @> instr Ast.I32_or @> instr Ast.F32_reinterpret_i32))
             ()))

let to_f32_s_fn =
  fn "moonbit.int128.to_f32_s" ~params:[ pref "a" ] ~results:[ vt_f32 ]
    ~locals:[]
    (is_neg "a"
    @> W.if_ ~result_ty:[ vt_f32 ]
         ~then_:
           (lg "a" @> call "moonbit.int128.neg"
           @> call "moonbit.int128.to_f32_u" @> f32 (-1.0) @> instr Ast.F32_mul)
         ~else_:(lg "a" @> call "moonbit.int128.to_f32_u") ())

let from_f64_u_fn =
  fn "moonbit.int128.from_f64_u" ~params:[ pf64 "x" ] ~results:[ vt_ref ]
    ~locals:[ l64 "hi"; l64 "lo" ]
    (lg "x" @> f64 (-1.0) @> instr Ast.F64_gt
    @> lg "x" @> f64 340282366920938463463374607431768211456.0
    @> instr Ast.F64_lt
    @> instr Ast.I32_and
    @> W.if_ ~result_ty:[ vt_ref ]
         ~then_:
           (lg "x" @> f64 18446744073709551616.0 @> instr Ast.F64_div
           @> instr Ast.I64_trunc_f64_u @> ls "hi"
           @> (lg "x" @> lg "hi" @> instr Ast.F64_convert_i64_u
               @> f64 18446744073709551616.0 @> instr Ast.F64_mul
               @> instr Ast.F64_sub @> instr Ast.I64_trunc_f64_u @> ls "lo")
           @> lg "lo" @> lg "hi" @> instr (Wasmgc_constr.struct_new tid))
         ~else_:[ Ast.Unreachable ] ())

let from_f64_s_fn =
  fn "moonbit.int128.from_f64_s" ~params:[ pf64 "x" ] ~results:[ vt_ref ]
    ~locals:[]
    (lg "x" @> f64 (-170141183460469231731687303715884105728.0)
    @> instr Ast.F64_ge
    @> lg "x" @> f64 170141183460469231731687303715884105728.0
    @> instr Ast.F64_lt
    @> instr Ast.I32_and
    @> W.if_ ~result_ty:[ vt_ref ]
         ~then_:
           (lg "x" @> f64 0.0 @> instr Ast.F64_lt
           @> W.if_ ~result_ty:[ vt_ref ]
                ~then_:
                  (lg "x" @> f64 (-1.0) @> instr Ast.F64_mul
                  @> call "moonbit.int128.from_f64_u"
                  @> call "moonbit.int128.neg")
                ~else_:(lg "x" @> call "moonbit.int128.from_f64_u") ())
         ~else_:[ Ast.Unreachable ] ())

let from_f64_sat_s_fn =
  fn "moonbit.int128.from_f64_sat_s" ~params:[ pf64 "x" ] ~results:[ vt_ref ]
    ~locals:[]
    (lg "x" @> lg "x" @> instr Ast.F64_ne
    @> W.if_ ~result_ty:[ vt_ref ]
         ~then_:(i64 0L @> i64 0L @> instr (Wasmgc_constr.struct_new tid))
         ~else_:
           (lg "x"
            @> f64 (-170141183460469231731687303715884105728.0)
            @> instr Ast.F64_le
            @> W.if_ ~result_ty:[ vt_ref ]
                 ~then_:
                   (i64 0L @> i64 (-0x8000000000000000L)
                  @> instr (Wasmgc_constr.struct_new tid))
                 ~else_:
                   (lg "x" @> f64 170141183460469231731687303715884105728.0
                    @> instr Ast.F64_ge
                    @> W.if_ ~result_ty:[ vt_ref ]
                         ~then_:
                           (i64 (-1L) @> i64 0x7fffffffffffffffL
                          @> instr (Wasmgc_constr.struct_new tid))
                         ~else_:(lg "x" @> call "moonbit.int128.from_f64_s")
                         ())
                 ())
         ())

let from_f64_sat_u_fn =
  fn "moonbit.int128.from_f64_sat_u" ~params:[ pf64 "x" ] ~results:[ vt_ref ]
    ~locals:[]
    (lg "x" @> lg "x" @> instr Ast.F64_ne
    @> W.if_ ~result_ty:[ vt_ref ]
         ~then_:(i64 0L @> i64 0L @> instr (Wasmgc_constr.struct_new tid))
         ~else_:
           (lg "x" @> f64 0.0 @> instr Ast.F64_le
            @> W.if_ ~result_ty:[ vt_ref ]
                 ~then_:(i64 0L @> i64 0L @> instr (Wasmgc_constr.struct_new tid))
                 ~else_:
                   (lg "x"
                    @> f64 340282366920938463463374607431768211456.0
                    @> instr Ast.F64_ge
                    @> W.if_ ~result_ty:[ vt_ref ]
                         ~then_:
                           (i64 (-1L) @> i64 (-1L)
                          @> instr (Wasmgc_constr.struct_new tid))
                         ~else_:(lg "x" @> call "moonbit.int128.from_f64_u")
                         ())
                 ())
         ())

let zero_global =
  Wasmgc_constr.global ~id_:(nm "moonbit.int128.zero") (W.immut vt_ref)
    (i64 0L @> i64 0L @> instr (Wasmgc_constr.struct_new tid))

let fields =
  zero_global :: add_fn @ sub_fn @ neg_fn @ mulhi_fn @ mul_fn @ and_fn @ or_fn
  @ xor_fn @ not_fn @ int8_clz_fn @ int8_ctz_fn @ int8_popcnt_fn @ int8_div_fn
  @ shl_fn @ shr_u_fn @ shr_s_fn @ eq_fn @ ne_fn @ lt_u_fn @ le_u_fn
  @ gt_u_fn @ ge_u_fn @ lt_s_fn @ le_s_fn @ gt_s_fn @ ge_s_fn
  @ compare_u_fn @ compare_s_fn @ clz_fn @ ctz_fn @ popcnt_fn @ div_u_fn
  @ rem_u_fn @ div_s_fn @ rem_s_fn @ from_i32_s_fn @ from_i32_u_fn
  @ from_i64_s_fn @ from_i64_u_fn @ to_i32_fn @ to_i64_fn @ to_f64_u_fn
  @ to_f64_s_fn @ to_f32_u_fn @ to_f32_s_fn @ from_f64_u_fn @ from_f64_s_fn
  @ from_f64_sat_s_fn
  @ from_f64_sat_u_fn

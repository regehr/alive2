; Lane 0 of the result is "undef urem 5", which has to be less than 5, but the
; target returns a huge value. GlobalISel expands urem by a constant into a
; multiply and a subtract that both use the dividend, without freezing it, so
; the uses of undef can see different values. srem fails too. With poison in
; place of undef, it verifies.
;
; reproduce with
;   build/backend-tv -mtriple=aarch64-unknown-linux-gnu --global-isel <this file>
; which reports "Value mismatch". Without --global-isel, it verifies. (On
; riscv64, GlobalISel can't legalize this function.)
;
; found in VectorCombine/X86/insert-binop-with-constant.ll,
; urem_constant_op1_not_undef_lane

define <2 x i64> @f(i64 %x) {
  %v = insertelement <2 x i64> undef, i64 %x, i32 1
  %r = urem <2 x i64> %v, <i64 5, i64 2>
  ret <2 x i64> %r
}

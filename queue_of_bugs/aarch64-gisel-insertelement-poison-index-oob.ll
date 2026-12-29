; The insertelement version of gisel-extractelement-poison-index-oob.ll, see
; there for the cause. If %i > 1, the target stores %x far outside of the stack
; slot that holds the vector.
;
; llc -mtriple=aarch64 -global-isel emits "str x0, [x9, w8, uxtw #3]", with no
; masking of the index.
;
; The vector has to be wider than 128 bits: legal inserts are lowered after the
; combiner that removes the mask, so they verify.
;
; Already reported (for extractelement):
; https://github.com/llvm/llvm-project/issues/257246
;
; reproduce with
;   build/backend-tv -mtriple=aarch64-unknown-linux-gnu -global-isel <this file>
; which reports "Source is more defined than target"

define <2 x i64> @f(i64 %x, i32 noundef %i) {
  %s = sub nuw i32 1, %i
  %w = insertelement <4 x i64> zeroinitializer, i64 %x, i32 %s
  %r = shufflevector <4 x i64> %w, <4 x i64> poison, <2 x i32> <i32 0, i32 1>
  ret <2 x i64> %r
}

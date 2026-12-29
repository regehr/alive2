; If %i > 1, the index is poison, so the source returns poison without UB. The
; target loads from far outside of the vector.
;
; llc -mtriple=aarch64 -global-isel emits "sub w8, w8, w1" and then
; "ldrb w0, [x0, w8, uxtw]", with no masking of the index.
;
; LegalizerHelper::getVectorElementPointer masks the index, but it doesn't
; freeze it first. The post-legalizer combiner then removes the mask, since the
; nuw implies that the index is at most 1. SelectionDAG verifies, since
; TargetLowering::getVectorSubVecPointer freezes the index before clamping it.
;
; Already reported: https://github.com/llvm/llvm-project/issues/257246
;
; reproduce with
;   build/backend-tv -mtriple=aarch64-unknown-linux-gnu -global-isel <this file>
;   build/backend-tv -mtriple=riscv64-unknown-linux-gnu -mattr=+rva23u64 -global-isel <this file>
; which report "Source is more defined than target"

define i8 @f(ptr %p, i32 noundef %i) {
  %s = sub nuw i32 1, %i
  %v = load <16 x i8>, ptr %p
  %r = extractelement <16 x i8> %v, i32 %s
  ret i8 %r
}

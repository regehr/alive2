; The two uses of one frozen value see different values. llc -mtriple=aarch64
; emits
;
;   tst  w8, #0x1          ; w8 is the frozen value (uninitialized)
;   mov  w8, #32           ; w8 is overwritten
;   csel w0, w0, w8, ne
;   orr  w8, w8, w1        ; w8 is used as the frozen value again
;
; so with bit 0 of w8 set and %y = 0, @g gets (%x, 0), but the source allows
; only (%x, 1) or (32, 0). riscv64 verifies.
;
; Known class of bug, see https://github.com/llvm/llvm-project/pull/249369
;
; reproduce with
;   build/backend-tv -mtriple=aarch64-unknown-linux-gnu <this file>
; which reports "Source is more defined than target"
;
; found in InstCombine/freeze.ll, or_select_multipleuses

declare void @g(i32, i1)

define void @f(i32 %x, i1 %y) {
  %f = freeze i1 poison
  %a = select i1 %f, i32 %x, i32 32
  %b = or i1 %f, %y
  call void @g(i32 %a, i1 %b)
  ret void
}

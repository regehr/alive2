; CHECK: 1 incorrect transformations
;
; The asm zeroes v0, which it declares clobbered, but the sum is kept in v0
; across the asm.
define <4 x i32> @f(<4 x i32> %a, <4 x i32> %b) {
  %s = add <4 x i32> %a, %b
  call void asm sideeffect "movi v0.2d, #0", "~{v0}"()
  ret <4 x i32> %s
}

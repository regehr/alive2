; CHECK: 1 correct transformations

; fixed-length vectors travel in register groups sized for VLEN = 128:
; the <4 x i16> in v8, and the <8 x i32> in v10-v11 rather than v9-v10
declare <8 x i32> @g(<4 x i16>, <8 x i32>)
define <8 x i32> @f(<8 x i32> %a, <4 x i16> %b) {
  %r = call <8 x i32> @g(<4 x i16> %b, <8 x i32> %a)
  %s = add <8 x i32> %r, %a
  ret <8 x i32> %s
}

; a fixed-length vector operand
define <4 x i32> @f(<4 x i32> %a, <4 x i32> %b) {
  %r = call <4 x i32> asm "vsetivli zero, 4, e32, m1, ta, ma\0Avmul.vv $0, $1, $2", "=^vr,^vr,^vr,~{vl},~{vtype}"(<4 x i32> %a, <4 x i32> %b)
  ret <4 x i32> %r
}

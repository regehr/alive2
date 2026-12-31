; TEST-ARGS: --single-vscale=2
; vrgather.vi splats one element, or zero when the index is out of range
define <16 x i8> @test(<16 x i8> %a, <16 x i8> %b) {
  %s = shufflevector <16 x i8> %a, <16 x i8> poison, <16 x i32> <i32 3, i32 3, i32 3, i32 3, i32 3, i32 3, i32 3, i32 3, i32 3, i32 3, i32 3, i32 3, i32 3, i32 3, i32 3, i32 3>
  %r = add <16 x i8> %s, %b
  ret <16 x i8> %r
}

; CHECK: 1 incorrect transformations
;
; q starts one byte past an 8-aligned p, so it is only 1-byte aligned,
; and the vle16.v that loads it is misaligned. The alignment the lifter
; works out from q's position must not claim more than that.
define <4 x i16> @test() { ret <4 x i16> <i16 5, i16 6, i16 7, i16 8> }

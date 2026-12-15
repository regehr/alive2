; CHECK: 1 correct transformations
;
; .LCPI0_1 has no .p2align of its own, but it starts 8 bytes after the
; 8-aligned .LCPI0_0, so it is 8-aligned too, and the vle16.v that loads
; it isn't misaligned. The lifter used to give it 1-byte alignment.
define <4 x i16> @test() { ret <4 x i16> <i16 5, i16 6, i16 7, i16 8> }

	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	ret
	adrp	x8, .LJTI0_0
	add	x8, x8, :lo12:.LJTI0_0
	adr	x9, .LBB0_1
	ldrb	w10, [x8, x1]
	add	x9, x9, x10, lsl #2
	br	x9
.LBB0_1:
	ret
.LBB0_2:
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
	.section	.rodata,"a",@progbits
.LJTI0_0:
	.byte	(.LBB0_1-.LBB0_1)>>2
	.byte	(.LBB0_2-.LBB0_1)>>2

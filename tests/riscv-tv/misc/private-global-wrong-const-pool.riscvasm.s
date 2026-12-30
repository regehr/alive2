	.text
	.globl	f
	.p2align	1
	.type	f,@function
f:
	lui	a0, %hi(.LCPI0_0)
	lw	a0, %lo(.LCPI0_0)(a0)
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
.L.LCPI0_0:
	.word	9
	.p2align	2, 0x0
.LCPI0_0:
	.word	11

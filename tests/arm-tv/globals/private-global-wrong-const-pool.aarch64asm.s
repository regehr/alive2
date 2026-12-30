	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	adrp	x8, .LCPI0_0
	ldr	w0, [x8, :lo12:.LCPI0_0]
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

	.text
	.globl	f
	.p2align	1
	.type	f,@function
f:
	lui	a0, %hi(.L.LA)
	addi	a0, a0, %lo(.L.LA)
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
	.section	.rodata,"a",@progbits
	.p2align	2, 0x0
.LA:
	.word	7
	.p2align	2, 0x0
.L.LA:
	.word	8

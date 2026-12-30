	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	adrp	x0, .L.LA
	add	x0, x0, :lo12:.L.LA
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

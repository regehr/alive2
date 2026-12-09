	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	.cfi_startproc
	sub	sp, sp, #8
	.cfi_def_cfa_offset 8
	str	x30, [sp]
	.cfi_offset w30, -8
	bl	g
	ldr	x30, [sp]
	add	sp, sp, #8
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
	.cfi_endproc

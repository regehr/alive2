	.text
	.globl	f
	.type	f,@function
f:
	mrs	x0, fpcr
	mov	x0, #0
	ret
.Lfunc_end0:
	.size	f, .-f

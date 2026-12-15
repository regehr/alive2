	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	ldur	h0, [x0, #-4]
	ret
.Lfunc_end0:
	.size	f, .-f

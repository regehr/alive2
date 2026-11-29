	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	add	x2, x0, #1
	//APP
	sub	x0, x1, x0
	//NO_APP
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f

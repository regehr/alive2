	.text
	.globl	f
	.type	f,@function
f:
	stnp q0, q1, [x0, #-16]
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f

	.text
	.globl	f
	.type	f,@function
f:
	stnp w1, w2, [x0, #-4]
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f

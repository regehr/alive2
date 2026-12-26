	.text
	.globl	f
	.type	f,@function
f:
	stnp s0, s1, [x0, #-4]
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f

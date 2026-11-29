	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	add	v0.4s, v0.4s, v1.4s
	//APP
	movi	v0.2d, #0
	//NO_APP
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f

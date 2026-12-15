	.text
	.globl	f
	.type	f,@function
f:
	bfcvtn	v0.4h, v0.4s
	bfcvtn2	v0.8h, v1.4s
	ret
.Lfunc_end0:
	.size	f, .-f

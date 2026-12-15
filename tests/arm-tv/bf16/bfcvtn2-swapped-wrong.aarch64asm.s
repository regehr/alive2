	.text
	.globl	f
	.type	f,@function
f:
	bfcvtn	v2.4h, v1.4s
	bfcvtn2	v2.8h, v0.4s
	mov	v0.16b, v2.16b
	ret
.Lfunc_end0:
	.size	f, .-f

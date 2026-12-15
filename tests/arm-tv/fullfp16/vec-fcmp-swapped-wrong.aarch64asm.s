	.text
	.globl	f
	.type	f,@function
f:
	fcmgt	v0.4h, v0.4h, v1.4h
	ret
.Lfunc_end0:
	.size	f, .-f

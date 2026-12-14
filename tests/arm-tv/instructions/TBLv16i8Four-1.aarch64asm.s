	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	tbl v0.16b, {v0.16b, v1.16b, v2.16b, v3.16b}, v4.16b
	ret
	.size	f, .-f

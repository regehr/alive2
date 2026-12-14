	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	mov v31.16b, v0.16b
	mov v0.16b, v1.16b
	tbl v0.8b, {v31.16b, v0.16b}, v2.8b
	ret
	.size	f, .-f

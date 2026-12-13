	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	prfm pldl1keep, [x0, x1]
	ret
	.size	f, .-f

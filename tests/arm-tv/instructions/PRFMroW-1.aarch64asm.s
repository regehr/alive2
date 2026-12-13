	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	prfm pldl1keep, [x0, w1, sxtw #3]
	ret
	.size	f, .-f

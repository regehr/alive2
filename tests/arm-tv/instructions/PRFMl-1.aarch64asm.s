	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	prfm pldl1keep, .Lx
	ret
.Lx:
	nop
	.size	f, .-f

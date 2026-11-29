	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	//APP
	cbz	x0, .LBB0_2
	//NO_APP
	mov	w0, #1
	ret
.LBB0_2:
	mov	w0, wzr
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f

	.text
	.globl	f
	.type	f,@function
f:
	vsetivli	zero, 2, e32, mf2, ta, ma
	vfwmaccbf16.vv	v9, v10, v8
	li	a0, 0
	ret
.Lfunc_end0:
	.size	f, .-f

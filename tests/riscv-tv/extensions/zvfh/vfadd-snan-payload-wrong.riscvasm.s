	.text
	.globl	f
	.type	f,@function
f:
	li	a0, 0x7c05
	vsetivli	zero, 4, e16, mf2, ta, ma
	vmv.v.x	v8, a0
	vfadd.vv	v9, v8, v8
	vsetivli	zero, 1, e64, m1, ta, ma
	vmv.x.s	a0, v9
	ret
.Lfunc_end0:
	.size	f, .-f

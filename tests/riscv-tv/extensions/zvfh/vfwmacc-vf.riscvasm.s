	.text
	.globl	f
	.type	f,@function
f:
	li	a0, 0x3c01
	fmv.h.x	fa0, a0
	vsetivli	zero, 2, e16, mf4, ta, ma
	vmv.v.x	v8, a0
	vsetivli	zero, 2, e32, mf2, ta, ma
	vmv.v.i	v9, 0
	vsetivli	zero, 2, e16, mf4, ta, ma
	vfwmacc.vf	v9, fa0, v8
	vsetivli	zero, 1, e64, m1, ta, ma
	vmv.x.s	a0, v9
	ret
.Lfunc_end0:
	.size	f, .-f

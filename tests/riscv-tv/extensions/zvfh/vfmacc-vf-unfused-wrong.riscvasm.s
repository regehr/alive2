	.text
	.globl	f
	.type	f,@function
f:
	li	a0, 0x3c01
	fmv.h.x	fa0, a0
	li	a1, 0xbc02
	vsetivli	zero, 4, e16, mf2, ta, ma
	vmv.v.x	v8, a0
	vmv.v.x	v9, a1
	vfmacc.vf	v9, fa0, v8
	vsetivli	zero, 1, e64, m1, ta, ma
	vmv.x.s	a0, v9
	ret
.Lfunc_end0:
	.size	f, .-f

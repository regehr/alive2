	.text
	.globl	f
	.type	f,@function
f:
	li	a0, 0x4000
	fmv.h.x	fa0, a0
	li	a1, 0x4040
	vsetivli	zero, 2, e16, mf4, ta, ma
	vmv.v.x	v8, a1
	li	a2, 0x3f800000
	vsetivli	zero, 2, e32, mf2, ta, ma
	vmv.v.x	v9, a2
	vsetivli	zero, 2, e16, mf4, ta, ma
	vfwmaccbf16.vf	v9, fa0, v8
	vsetivli	zero, 1, e64, m1, ta, ma
	vmv.x.s	a0, v9
	ret
.Lfunc_end0:
	.size	f, .-f

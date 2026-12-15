	.text
	.globl	f
	.type	f,@function
f:
	li	a0, 0x3c00
	fmv.w.x	fa0, a0
	vsetivli	zero, 4, e16, mf2, ta, ma
	vmv.v.x	v8, a0
	vfadd.vf	v9, v8, fa0
	vsetivli	zero, 1, e64, m1, ta, ma
	vmv.x.s	a0, v9
	ret
.Lfunc_end0:
	.size	f, .-f

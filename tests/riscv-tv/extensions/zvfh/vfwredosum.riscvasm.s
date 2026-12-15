	.text
	.globl	f
	.type	f,@function
f:
	li	a0, 0x45000000
	fmv.w.x	fa0, a0
	li	a1, 0x3c003c00
	vsetivli	zero, 2, e32, mf2, ta, ma
	vmv.v.x	v8, a1
	vsetivli	zero, 1, e32, m1, ta, ma
	vfmv.s.f	v9, fa0
	vsetivli	zero, 2, e16, mf4, ta, ma
	vfwredosum.vs	v10, v8, v9
	vsetivli	zero, 1, e32, m1, ta, ma
	vfmv.f.s	fa0, v10
	fmv.x.w	a0, fa0
	ret
.Lfunc_end0:
	.size	f, .-f

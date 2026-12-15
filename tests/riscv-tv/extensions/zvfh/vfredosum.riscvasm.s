	.text
	.globl	f
	.type	f,@function
f:
	li	a0, 0x6800
	fmv.h.x	fa0, a0
	vsetivli	zero, 4, e64, m1, ta, ma
	li	a1, 0x3c003c00
	vmv.v.i	v8, 0
	vsetivli	zero, 1, e32, m1, tu, ma
	vmv.s.x	v8, a1
	vsetivli	zero, 4, e16, mf2, ta, ma
	vfmv.s.f	v9, fa0
	vfredosum.vs	v10, v8, v9
	vfmv.f.s	fa0, v10
	fmv.x.h	a0, fa0
	ret
.Lfunc_end0:
	.size	f, .-f

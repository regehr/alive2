	.text
	.globl	f
	.type	f,@function
f:
	li	a0, 0x3ff0020000001000
	vsetivli	zero, 4, e64, m2, ta, ma
	vmv.v.x	v8, a0
	vsetivli	zero, 4, e32, m1, ta, ma
	vfncvt.rod.f.f.w	v10, v8
	vsetivli	zero, 4, e16, mf2, ta, ma
	vfncvt.f.f.w	v11, v10
	vsetivli	zero, 1, e64, m1, ta, ma
	vmv.x.s	a0, v11
	ret
.Lfunc_end0:
	.size	f, .-f

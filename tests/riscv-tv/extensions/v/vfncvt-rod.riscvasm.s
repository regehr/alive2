	.text
	.globl	f
	.type	f,@function
f:
	li	a0, 0x3ff0000000100000
	vsetivli	zero, 2, e64, m1, ta, ma
	vmv.v.x	v8, a0
	vsetivli	zero, 2, e32, mf2, ta, ma
	vfncvt.rod.f.f.w	v9, v8
	vsetivli	zero, 1, e64, m1, ta, ma
	vmv.x.s	a0, v9
	ret
.Lfunc_end0:
	.size	f, .-f

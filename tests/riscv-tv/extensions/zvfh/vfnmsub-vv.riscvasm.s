	.text
	.globl	f
	.type	f,@function
f:
	li	a0, 0x4000
	li	a1, 0x4200
	li	a2, 0x3c00
	vsetivli	zero, 4, e16, mf2, ta, ma
	vmv.v.x	v10, a0
	vmv.v.x	v8, a1
	vmv.v.x	v9, a2
	vfnmsub.vv	v8, v10, v9
	vsetivli	zero, 1, e64, m1, ta, ma
	vmv.x.s	a0, v8
	ret
.Lfunc_end0:
	.size	f, .-f

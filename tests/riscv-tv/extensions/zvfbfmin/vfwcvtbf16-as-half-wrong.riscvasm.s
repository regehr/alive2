	.text
	.globl	f
	.type	f,@function
f:
	vsetivli	zero, 4, e16, mf2, ta, ma
	vfwcvt.f.f.v	v9, v8
	vmv1r.v	v8, v9
	ret
.Lfunc_end0:
	.size	f, .-f

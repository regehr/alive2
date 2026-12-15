	.text
	.globl	f
	.type	f,@function
f:
	vsetivli	zero, 4, e32, m1, ta, ma
	vfwcvtbf16.f.f.v	v9, v8
	vmv1r.v	v8, v9
	ret
.Lfunc_end0:
	.size	f, .-f

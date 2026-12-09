	.text
	.file	1 "foo.ll"
	.globl	f
	.type	f,@function
f:
	.loc	1 0 0
	addi	sp, sp, -16
	sd	ra, 8(sp)
	vsetivli	zero, 1, e8, m1, ta, ma
	vmv1r.v	v10, v9
	call	g
	.loc	1 1 0
	vsetvli	a0, zero, e32, m1, ta, ma
	vadd.vv	v8, v8, v10
	.loc	1 2 0
	ld	ra, 8(sp)
	addi	sp, sp, 16
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f

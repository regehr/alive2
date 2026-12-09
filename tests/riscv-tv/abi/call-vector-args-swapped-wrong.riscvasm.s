	.text
	.file	1 "foo.ll"
	.globl	f
	.type	f,@function
f:
	.loc	1 0 0
	addi	sp, sp, -48
	sd	ra, 40(sp)
	csrr	a0, vlenb
	sub	sp, sp, a0
	addi	a0, sp, 32
	vs1r.v	v8, (a0)
	call	g
	addi	a0, sp, 32
	vl1r.v	v9, (a0)
	.loc	1 1 0
	vsetvli	a0, zero, e32, m1, ta, ma
	vadd.vv	v8, v8, v9
	.loc	1 2 0
	csrr	a0, vlenb
	add	sp, sp, a0
	ld	ra, 40(sp)
	addi	sp, sp, 48
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f

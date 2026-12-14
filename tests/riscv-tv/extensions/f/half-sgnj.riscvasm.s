	.attribute	5, "rv64i2p1_f2p2_d2p2_zfa1p0_zfh1p0"
	.text
	.globl	test
	.type	test,@function
test:
	fsgnj.h	ft0, fa0, fa1
	fsgnjn.h	ft0, ft0, fa2
	fsgnjx.h	fa0, ft0, fa0
	ret
	.size	test, .-test

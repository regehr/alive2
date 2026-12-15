	.text
	.globl	f
	.type	f,@function
f:
	mov	w8, #0x7e03
	fmov	h0, w8
	fmov	h1, wzr
	mov	w8, #0x7e05
	fmov	h2, w8
	fmadd	h0, h0, h1, h2
	fmov	w0, h0
	ret
.Lfunc_end0:
	.size	f, .-f

.option arch, +zknd
.text
.globl f
.type f,@function
f:
aes64im a0, a0
ret
.Lfunc_end0:
.size f,.-f

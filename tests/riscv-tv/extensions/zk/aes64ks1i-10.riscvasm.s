.option arch, +zkne
.text
.globl f
.type f,@function
f:
aes64ks1i a0, a0, 10
ret
.Lfunc_end0:
.size f,.-f

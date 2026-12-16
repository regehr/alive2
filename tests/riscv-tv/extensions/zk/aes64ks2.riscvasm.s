.option arch, +zkne
.text
.globl f
.type f,@function
f:
aes64ks2 a0, a0, a1
ret
.Lfunc_end0:
.size f,.-f

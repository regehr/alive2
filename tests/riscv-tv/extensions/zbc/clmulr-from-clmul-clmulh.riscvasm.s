.option arch, +zbc
.text
.globl f
.type f,@function
f:
clmul a2, a0, a1
clmulh a3, a0, a1
srli a2, a2, 63
slli a3, a3, 1
or a0, a2, a3
ret
.Lfunc_end0:
.size f,.-f

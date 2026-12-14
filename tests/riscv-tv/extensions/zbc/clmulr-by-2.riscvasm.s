.option arch, +zbc
.text
.globl f
.type f,@function
f:
li a1, 2
clmulr a0, a0, a1
ret
.Lfunc_end0:
.size f,.-f

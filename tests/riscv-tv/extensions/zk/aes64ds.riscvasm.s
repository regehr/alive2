.option arch, +zkne,+zknd
.text
.globl f
.type f,@function
f:
aes64ds a0, a0, a1
ret
.Lfunc_end0:
.size f,.-f

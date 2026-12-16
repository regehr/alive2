.option arch, +zkne,+zknd
.text
.globl f
.type f,@function
f:
aes64es a0, a1, a0
ret
.Lfunc_end0:
.size f,.-f

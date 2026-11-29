.text
.globl f
.type f,@function
f:
addi a2, a0, 1
#APP
sub a0, a1, a0
#NO_APP
ret
.Lfunc_end0:
.size f,.-f

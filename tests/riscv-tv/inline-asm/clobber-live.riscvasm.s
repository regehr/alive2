.text
.globl f
.type f,@function
f:
mul a1, a1, a0
#APP
li t0, 0
add a0, a0, t0
#NO_APP
add a0, a0, a1
ret
.Lfunc_end0:
.size f,.-f

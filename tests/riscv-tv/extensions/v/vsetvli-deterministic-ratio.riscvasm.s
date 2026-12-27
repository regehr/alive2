.text
.globl f
.type f,@function
f:
vsetvli a1, a0, e32, m1, ta, ma
vsetvli a2, a0, e64, m2, ta, ma
sub a0, a1, a2
ret
.Lfunc_end0:
.size f,.-f

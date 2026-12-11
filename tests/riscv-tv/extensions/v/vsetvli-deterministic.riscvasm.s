.text
.globl f
.type f,@function
f:
vsetivli a0, 5, e32, m1, ta, ma
vsetivli a1, 5, e32, m1, ta, ma
sub a0, a0, a1
ret
.Lfunc_end0:
.size f,.-f

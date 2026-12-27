.text
.globl f
.type f,@function
f:
vsetivli a0, 9, e32, m2, ta, ma
vsetivli a1, 10, e32, m2, ta, ma
sub a0, a0, a1
ret
.Lfunc_end0:
.size f,.-f

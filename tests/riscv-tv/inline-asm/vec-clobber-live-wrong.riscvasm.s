.text
.globl f
.type f,@function
f:
vsetvli a0, zero, e32, m1, ta, ma
vadd.vv v8, v8, v9
#APP
vsetvli t0, zero, e32, m1, ta, ma
vmv.v.i v8, 0
#NO_APP
ret
.Lfunc_end0:
.size f,.-f

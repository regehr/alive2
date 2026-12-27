.text
.globl f
.type f,@function
f:
beqz a1, .LBB0_3
vsetvli a2, zero, e32, m1, ta, ma
.LBB0_3:
vmv.v.i v8, 1
vs1r.v v8, (a0)
ret
.Lfunc_end0:
.size f,.-f

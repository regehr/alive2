.text
.globl f
.type f,@function
f:
li a3, 2
li a0, 0
vsetvli a2, zero, e32, m1, ta, ma
.LBB0_1:
vmv.v.i v8, 1
vsetvli a2, zero, e64, m1, ta, ma
vmv.x.s a4, v8
add a0, a0, a4
addi a3, a3, -1
vsetvli a2, zero, e16, m1, ta, ma
bnez a3, .LBB0_1
ret
.Lfunc_end0:
.size f,.-f

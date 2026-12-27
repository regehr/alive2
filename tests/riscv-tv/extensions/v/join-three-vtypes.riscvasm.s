.text
.globl f
.type f,@function
f:
beqz a1, .LBB0_2
li a3, 1
beq a1, a3, .LBB0_1
vsetvli a2, zero, e32, m1, ta, ma
j .LBB0_3
.LBB0_1:
vsetvli a2, zero, e8, m1, ta, ma
j .LBB0_3
.LBB0_2:
vsetvli a2, zero, e16, m1, ta, ma
.LBB0_3:
vmv.v.i v8, 1
vsetivli zero, 1, e64, m1, ta, ma
vmv.x.s a0, v8
ret
.Lfunc_end0:
.size f,.-f

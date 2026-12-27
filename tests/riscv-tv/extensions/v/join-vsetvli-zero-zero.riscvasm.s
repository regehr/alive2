.text
.globl f
.type f,@function
f:
beqz a1, .LBB0_2
vsetivli zero, 4, e32, m1, ta, ma
j .LBB0_3
.LBB0_2:
vsetivli zero, 4, e16, mf2, ta, ma
.LBB0_3:
vsetvli zero, zero, e8, mf4, ta, ma
csrr a0, vl
ret
.Lfunc_end0:
.size f,.-f

.text
.globl f
.type f,@function
f:
vsetvli a2, zero, e32, m1, ta, ma
vmv.v.i v8, 0
beqz a1, .LBB0_2
vsetivli zero, 2, e32, m1, tu, ma
j .LBB0_3
.LBB0_2:
vsetivli zero, 2, e32, m1, ta, ma
.LBB0_3:
vmv.v.i v8, 1
vsetivli zero, 1, e64, m1, ta, ma
vslidedown.vi v8, v8, 1
vmv.x.s a0, v8
ret
.Lfunc_end0:
.size f,.-f

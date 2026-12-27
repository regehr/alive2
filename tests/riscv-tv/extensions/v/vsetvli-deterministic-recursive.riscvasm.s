.text
.globl f
.type f,@function
f:
.cfi_startproc
addi sp, sp, -16
.cfi_def_cfa_offset 16
sd ra, 8(sp)
vsetvli a1, a0, e32, m1, ta, ma
vsetvli a2, a0, e32, m1, ta, ma
sub a1, a1, a2
add a0, a0, a1
.file 1 "foo.ll"
.loc 1 1 0
call f
ld ra, 8(sp)
addi sp, sp, 16
ret
.cfi_endproc
.Lfunc_end0:
.size f,.-f

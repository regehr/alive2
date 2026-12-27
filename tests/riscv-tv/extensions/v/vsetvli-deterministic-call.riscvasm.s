.text
.globl f
.type f,@function
f:
.cfi_startproc
addi sp, sp, -32
.cfi_def_cfa_offset 32
sd ra, 24(sp)
sd s0, 16(sp)
sd s1, 8(sp)
mv s0, a0
vsetvli s1, s0, e32, m1, ta, ma
.file 1 "foo.ll"
.loc 1 1 0
call g
vsetvli a0, s0, e32, m1, ta, ma
sub a0, s1, a0
ld ra, 24(sp)
ld s0, 16(sp)
ld s1, 8(sp)
addi sp, sp, 32
ret
.cfi_endproc
.Lfunc_end0:
.size f,.-f

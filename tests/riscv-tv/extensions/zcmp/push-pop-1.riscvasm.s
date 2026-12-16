.option arch, rv64imafd_zicsr_zca_zcb_zcmp
.text
.globl f
.type f,@function
f:
cm.push {ra, s0-s2}, -48
li s0, 1
li s1, 2
li s2, 3
li ra, 4
cm.pop {ra, s0-s2}, 48
ret
.Lfunc_end0:
.size f,.-f

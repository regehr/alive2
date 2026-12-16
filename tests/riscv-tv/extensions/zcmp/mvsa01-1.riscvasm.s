.option arch, rv64imafd_zicsr_zca_zcb_zcmp
.text
.globl f
.type f,@function
f:
cm.push {ra, s0-s1}, -32
cm.mvsa01 s0, s1
li a0, 0
li a1, 0
cm.mva01s s1, s0
sub a0, a0, a1
cm.popret {ra, s0-s1}, 32
.Lfunc_end0:
.size f,.-f

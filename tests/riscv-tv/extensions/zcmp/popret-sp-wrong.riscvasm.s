.option arch, rv64imafd_zicsr_zca_zcb_zcmp
.text
.globl f
.type f,@function
f:
cm.push {ra, s0}, -32
cm.popret {ra, s0}, 16
.Lfunc_end0:
.size f,.-f

.option arch, rv64imafd_zicsr_zca_zcb_zcmp
.text
.globl f
.type f,@function
f:
cm.push {ra, s0-s11}, -160
li s11, 7
li s3, 9
mv a0, s3
cm.popretz {ra, s0-s11}, 160
.Lfunc_end0:
.size f,.-f

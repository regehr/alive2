.option arch, rv64imafd_zicsr_zca_zcb_zcmp
.text
.globl f
.type f,@function
f:
mv t0, s1
cm.push {ra, s0-s1}, -32
ld a1, 8(sp)
xor a1, a1, t0
add a0, a0, a1
cm.pop {ra, s0-s1}, 32
ret
.Lfunc_end0:
.size f,.-f

.option arch, rv64imafd_zicsr_zca_zcb_zcmp
.text
.globl f
.type f,@function
f:
mv t0, s1
mv t1, s0
mv t2, ra
cm.push {ra, s0-s1}, -32
ld a1, 24(sp)
ld a2, 16(sp)
ld a3, 8(sp)
xor a1, a1, t0
xor a2, a2, t1
xor a3, a3, t2
or a1, a1, a2
or a1, a1, a3
add a0, a0, a1
cm.pop {ra, s0-s1}, 32
ret
.Lfunc_end0:
.size f,.-f

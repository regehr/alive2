.text
.globl test
.type test,@function
test:
vsetivli zero, 1, e8, m1, ta, ma
vl4re16.v v4, (a1)
vl8re32.v v8, (a1)
vmv4r.v v16, v4
addi t0, a0, 0
vs4r.v v16, (t0)
vmv8r.v v16, v8
addi t0, a0, 64
vs8r.v v16, (t0)
ret
.Lfunc_end0:
.size test,.-test

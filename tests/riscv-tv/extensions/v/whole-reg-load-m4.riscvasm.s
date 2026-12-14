.text
.globl test
.type test,@function
test:
vl4re8.v v4, (a1)
vl4re32.v v8, (a1)
vl4re64.v v12, (a1)
addi t0, a0, 0
vs4r.v v4, (t0)
addi t0, a0, 64
vs4r.v v8, (t0)
addi t0, a0, 128
vs4r.v v12, (t0)
ret
.Lfunc_end0:
.size test,.-test

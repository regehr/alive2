.text
.globl test
.type test,@function
test:
vl1re16.v v1, (a1)
vl1re64.v v2, (a1)
vl2re16.v v4, (a1)
vl2re32.v v6, (a1)
vl2re64.v v8, (a1)
addi t0, a0, 0
vs1r.v v1, (t0)
addi t0, a0, 16
vs1r.v v2, (t0)
addi t0, a0, 32
vs2r.v v4, (t0)
addi t0, a0, 64
vs2r.v v6, (t0)
addi t0, a0, 96
vs2r.v v8, (t0)
ret
.Lfunc_end0:
.size test,.-test

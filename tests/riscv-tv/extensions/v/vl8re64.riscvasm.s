.text
.globl test
.type test,@function
test:
vl8re64.v v24, (a1)
addi t0, a0, 0
vs8r.v v24, (t0)
ret
.Lfunc_end0:
.size test,.-test

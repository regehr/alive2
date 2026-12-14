.text
.globl test
.type test,@function
test:
vl8re8.v v8, (a1)
addi t0, a0, 0
vs8r.v v8, (t0)
ret
.Lfunc_end0:
.size test,.-test

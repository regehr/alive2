.text
.globl test
.type test,@function
test:
vsetivli zero, 2, e16, m1, ta, ma
vle16.v v12, (a2)
vloxseg2ei16.v v8, (a1), v12
vse16.v v8, (a0)
addi t0, a0, 4
vse16.v v9, (t0)
ret
.Lfunc_end0:
.size test,.-test

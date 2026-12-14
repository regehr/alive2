.text
.globl test
.type test,@function
test:
vsetivli zero, 2, e32, m1, ta, ma
vle32.v v12, (a2)
vsetivli zero, 2, e16, m1, ta, ma
vle16.v v8, (a1)
addi t1, a1, 4
vle16.v v9, (t1)
vsoxseg2ei32.v v8, (a0), v12
ret
.Lfunc_end0:
.size test,.-test

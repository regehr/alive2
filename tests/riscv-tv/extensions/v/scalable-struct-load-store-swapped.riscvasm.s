.text
.globl test
.type test,@function
test:
csrr a2, vlenb
add a3, a0, a2
vl1re32.v v8, (a3)
vl1re32.v v9, (a0)
add a2, a2, a1
vs1r.v v9, (a2)
vs1r.v v8, (a1)
ret
.Lfunc_end0:
.size test,.-test

.text
.globl test
.type test,@function
test:
vsetvli t0, a1, e8, m8, ta, ma
vwadd.vv v8, v16, v24
ret
.Lfunc_end0:
.size test,.-test

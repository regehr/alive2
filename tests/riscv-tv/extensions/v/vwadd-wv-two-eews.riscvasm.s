.text
.globl test
.type test,@function
test:
vsetvli t0, a1, e8, m1, ta, ma
vwadd.wv v8, v10, v10
ret
.Lfunc_end0:
.size test,.-test

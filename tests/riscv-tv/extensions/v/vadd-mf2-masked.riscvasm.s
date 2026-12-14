.text
.globl test
.type test,@function
test:
vsetivli zero, 8, e8, mf2, tu, mu
vadd.vv v8, v8, v9, v0.t
ret
.Lfunc_end0:
.size test,.-test

.text
.globl test
.type test,@function
test:
vsetivli zero, 16, e8, m1, ta, ma
vrgather.vi v10, v8, 3
vrgather.vi v11, v8, 20
vadd.vv v8, v10, v9
vadd.vv v8, v8, v11
ret
.Lfunc_end0:
.size test,.-test

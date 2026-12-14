.text
.globl test
.type test,@function
test:
vsetivli zero, 1, e32, mf2, ta, ma
vfwsub.vv v10, v8, v9
vmv1r.v v8, v10
ret
.Lfunc_end0:
.size test,.-test

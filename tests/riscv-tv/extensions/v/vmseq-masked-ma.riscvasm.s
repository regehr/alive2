.text
.globl test
.type test,@function
test:
vsetivli zero, 16, e8, m1, ta, ma
vmseq.vv v10, v8, v9, v0.t
vmand.mm v0, v10, v0
ret
.Lfunc_end0:
.size test,.-test

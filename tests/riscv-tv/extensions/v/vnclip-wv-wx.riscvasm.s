.text
.globl test
.type test,@function
test:
vsetivli zero, 2, e32, m1, ta, ma
vle32.v v12, (a4)
vsetivli zero, 2, e16, m1, ta, ma
vle16.v v8, (a1)
csrwi vxrm, 2
vnclipu.wv v10, v12, v8
addi t0, a0, 0
vse16.v v10, (t0)
vnclipu.wx v10, v12, a3
addi t0, a0, 8
vse16.v v10, (t0)
vnclip.wv v10, v12, v8
addi t0, a0, 16
vse16.v v10, (t0)
ret
.Lfunc_end0:
.size test,.-test

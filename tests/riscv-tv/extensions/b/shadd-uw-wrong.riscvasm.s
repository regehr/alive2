.text
.globl test
.type test,@function
test:
sh3add a2, a0, a1
sh1add.uw a3, a0, a1
sh2add.uw a4, a0, a1
sh3add.uw a5, a0, a1
xor a2, a2, a3
xor a2, a2, a4
xor a0, a2, a5
ret
.Lfunc_end0:
.size test,.-test

.text
.globl test
.type test,@function
test:
mulh a2, a0, a1
mulhsu a3, a0, a1
mulhu a4, a0, a1
add a0, a2, a3
add a0, a0, a4
ret
.Lfunc_end0:
.size test,.-test

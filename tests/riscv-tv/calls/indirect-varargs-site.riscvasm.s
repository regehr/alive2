.text
.globl test
.type test,@function
test:
lla t1, g
li a0, 1
jr t1
.Lfunc_end0:
.size test,.-test

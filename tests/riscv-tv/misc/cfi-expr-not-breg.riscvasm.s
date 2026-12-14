.text
.globl test
.type test,@function
test:
.cfi_startproc
.cfi_escape 0x0f, 0x01, 0x96
ret
.cfi_endproc
.Lfunc_end0:
.size test,.-test

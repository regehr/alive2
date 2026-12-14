.text
.globl test
.type test,@function
test:
.cfi_startproc
.cfi_escape 0x0f, 0x02, 0x72, 0x08
ret
.cfi_endproc
.Lfunc_end0:
.size test,.-test

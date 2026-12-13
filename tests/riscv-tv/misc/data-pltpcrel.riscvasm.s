.text
.globl f
.type f,@function
f:
ret
.section .rodata
p:
.word %pltpcrel(f)

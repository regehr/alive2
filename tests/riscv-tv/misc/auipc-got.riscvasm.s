.text
.globl test
.type test,@function
test:
.Lpcrel_hi0:
auipc a0, %got_pcrel_hi(x)
ld a0, %pcrel_lo(.Lpcrel_hi0)(a0)
ret
.Lfunc_end0:
.size test,.-test

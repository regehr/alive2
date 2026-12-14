; fsgnj.h, fsgnjn.h, and fsgnjx.h take the magnitude of rs1 and the sign of
; rs2, of its negation, and of the xor of the two signs
define half @test(half %a, half %b, half %c) {
  %t0 = call half @llvm.copysign.f16(half %a, half %b)
  %nc = fneg half %c
  %t1 = call half @llvm.copysign.f16(half %t0, half %nc)
  %abits = bitcast half %a to i16
  %asign = and i16 %abits, -32768
  %t1bits = bitcast half %t1 to i16
  %t2bits = xor i16 %t1bits, %asign
  %t2 = bitcast i16 %t2bits to half
  ret half %t2
}

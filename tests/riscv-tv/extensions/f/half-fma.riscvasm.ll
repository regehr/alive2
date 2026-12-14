; fmadd.h computes a*b+c, fmsub.h a*b-c, fnmadd.h -(a*b)-c, and fnmsub.h
; -(a*b)+c, each with a single rounding
define half @test(half %a, half %b, half %c) {
  %nc = fneg half %c
  %t0 = call half @llvm.fma.f16(half %a, half %b, half %c)
  %t1 = call half @llvm.fma.f16(half %t0, half %b, half %nc)
  %n1 = fneg half %t1
  %t2 = call half @llvm.fma.f16(half %n1, half %b, half %nc)
  %n2 = fneg half %t2
  %t3 = call half @llvm.fma.f16(half %n2, half %b, half %c)
  ret half %t3
}

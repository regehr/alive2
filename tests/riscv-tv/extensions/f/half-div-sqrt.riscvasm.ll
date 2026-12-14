; fdiv.h and fsqrt.h
define half @test(half %a, half %b) {
  %t0 = fdiv half %a, %b
  %t1 = call half @llvm.sqrt.f16(half %t0)
  ret half %t1
}

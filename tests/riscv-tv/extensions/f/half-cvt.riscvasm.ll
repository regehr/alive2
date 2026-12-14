; fcvt.h.wu, fcvt.h.l, and fcvt.h.lu convert from unsigned 32-bit, signed
; 64-bit, and unsigned 64-bit integers
define half @test(i64 %a, i64 %b, i64 %c) {
  %a32 = trunc i64 %a to i32
  %fa = uitofp i32 %a32 to half
  %fb = sitofp i64 %b to half
  %fc = uitofp i64 %c to half
  %t = fadd half %fa, %fb
  %r = fadd half %t, %fc
  ret half %r
}

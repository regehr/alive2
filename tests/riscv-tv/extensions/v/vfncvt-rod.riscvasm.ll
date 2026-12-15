; vfncvt.rod.f.f.w rounds to odd: 1 + 2^-32 truncates to 1.0, which is
; inexact, so the low bit is set (0x3f800001)
define i64 @f() {
  ret i64 4575657226768744449
}

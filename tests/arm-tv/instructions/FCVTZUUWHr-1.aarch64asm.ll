; fcvtzu w0, h0: saturating half -> u32 conversion, rounding toward zero

define i32 @f(half %h) {
  %r = call i32 @llvm.fptoui.sat.i32.f16(half %h)
  ret i32 %r
}

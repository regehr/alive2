define i8 @f(i8 %a) {
  %w = sext i8 %a to i16
  %s = shl i16 %w, 2
  %c = call i16 @llvm.smax.i16(i16 %s, i16 0)
  %d = call i16 @llvm.smin.i16(i16 %c, i16 255)
  %r = trunc i16 %d to i8
  ret i8 %r
}

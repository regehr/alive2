define i32 @f(i64 %a) {
  %w = sext i64 %a to i65
  %r1 = add i65 %w, 64
  %s = ashr i65 %r1, 7
  %c = call i65 @llvm.smax.i65(i65 %s, i65 0)
  %d = call i65 @llvm.smin.i65(i65 %c, i65 4294967295)
  %r = trunc i65 %d to i32
  ret i32 %r
}

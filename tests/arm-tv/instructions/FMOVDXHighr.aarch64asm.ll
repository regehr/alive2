define i64 @f(<2 x i64> %v) {
  %e = extractelement <2 x i64> %v, i32 1
  ret i64 %e
}

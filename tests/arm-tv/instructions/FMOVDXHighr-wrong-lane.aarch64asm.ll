; CHECK: 1 incorrect transformations
; fmov reads the top lane, but the source returns the bottom one

define i64 @f(<2 x i64> %v) {
  %e = extractelement <2 x i64> %v, i32 0
  ret i64 %e
}

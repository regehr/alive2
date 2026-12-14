; st1 of one lane, with post-indexing by a register
define void @f(<2 x i64> %v, ptr %p, i64 %n) {
  %x = extractelement <2 x i64> %v, i64 1
  store i64 %x, ptr %p, align 1
  ret void
}

; st1 of one lane of v31
define void @f(<4 x i32> %v, ptr %p) {
  %x = extractelement <4 x i32> %v, i64 2
  store i32 %x, ptr %p, align 1
  ret void
}

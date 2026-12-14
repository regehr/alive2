; str of a Q register with pre-indexing
define void @f(<4 x i32> %v, ptr %p) {
  %a = getelementptr i8, ptr %p, i64 16
  store <4 x i32> %v, ptr %a, align 1
  ret void
}

; st2 from one lane: lane 3 of v0, then lane 3 of v1
define void @f(<4 x i32> %a, <4 x i32> %b, ptr %p) {
  %x = extractelement <4 x i32> %a, i64 3
  %y = extractelement <4 x i32> %b, i64 3
  store i32 %x, ptr %p
  %q = getelementptr i8, ptr %p, i64 4
  store i32 %y, ptr %q
  ret void
}

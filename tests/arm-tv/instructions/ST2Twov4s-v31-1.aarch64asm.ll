; st2 whose register list wraps from v31 to v0
define void @f(<4 x i32> %a, <4 x i32> %b, ptr %p) {
  %i = shufflevector <4 x i32> %a, <4 x i32> %b, <8 x i32> <i32 0, i32 4, i32 1, i32 5, i32 2, i32 6, i32 3, i32 7>
  store <8 x i32> %i, ptr %p, align 1
  ret void
}

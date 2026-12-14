; st2 with post-indexing by a register
define void @f(<8 x i8> %a, <8 x i8> %b, ptr %p, i64 %n) {
  %i = shufflevector <8 x i8> %a, <8 x i8> %b, <16 x i32> <i32 0, i32 8, i32 1, i32 9, i32 2, i32 10, i32 3, i32 11, i32 4, i32 12, i32 5, i32 13, i32 6, i32 14, i32 7, i32 15>
  store <16 x i8> %i, ptr %p, align 1
  ret void
}

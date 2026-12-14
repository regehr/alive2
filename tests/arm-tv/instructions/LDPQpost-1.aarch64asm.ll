; ldp with post-indexing, of two Q registers
define <4 x i32> @f(ptr %p) {
  %b = getelementptr i8, ptr %p, i64 16
  %x = load <4 x i32>, ptr %p
  %y = load <4 x i32>, ptr %b
  %r = sub <4 x i32> %x, %y
  ret <4 x i32> %r
}

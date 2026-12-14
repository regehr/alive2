; ldp with pre-indexing, of two Q registers
define <4 x i32> @f(ptr %p) {
  %a = getelementptr i8, ptr %p, i64 32
  %b = getelementptr i8, ptr %p, i64 48
  %x = load <4 x i32>, ptr %a
  %y = load <4 x i32>, ptr %b
  %r = sub <4 x i32> %x, %y
  ret <4 x i32> %r
}

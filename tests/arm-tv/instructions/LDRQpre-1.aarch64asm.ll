; ldr of a Q register with pre-indexing
define <4 x i32> @f(ptr %p) {
  %a = getelementptr i8, ptr %p, i64 16
  %x = load <4 x i32>, ptr %a
  ret <4 x i32> %x
}

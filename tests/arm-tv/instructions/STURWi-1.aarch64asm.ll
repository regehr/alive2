; stur of a W register, at a negative offset
define void @f(ptr %p, i32 %x) {
  %a = getelementptr i8, ptr %p, i64 -4
  store i32 %x, ptr %a, align 1
  ret void
}

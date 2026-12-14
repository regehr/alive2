; stur of an X register, at a negative offset
define void @f(ptr %p, i64 %x) {
  %a = getelementptr i8, ptr %p, i64 -8
  store i64 %x, ptr %a, align 1
  ret void
}

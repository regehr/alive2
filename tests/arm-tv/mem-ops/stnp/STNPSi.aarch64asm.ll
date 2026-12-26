define void @f(ptr %p, float %a, float %b) {
  %p0 = getelementptr i8, ptr %p, i64 -4
  %p1 = getelementptr i8, ptr %p, i64 0
  store float %a, ptr %p0, align 1
  store float %b, ptr %p1, align 1
  ret void
}

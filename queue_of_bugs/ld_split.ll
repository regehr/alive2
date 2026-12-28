target datalayout = "e-p:16:16:16"
define ptr @src(ptr %p, ptr %p2) {
  %s = alloca [4 x i8], align 2
  %s1 = getelementptr i8, ptr %s, i16 1
  %s2 = getelementptr i8, ptr %s, i16 2
  store ptr %p, ptr %s
  store ptr %p2, ptr %s2
  %a = load i16, ptr %s1, align 1
  %q = inttoptr i16 %a to ptr
  ret ptr %q
}
define ptr @tgt(ptr %p, ptr %p2) {
  %s = alloca [4 x i8], align 2
  %s1 = getelementptr i8, ptr %s, i16 1
  %s2 = getelementptr i8, ptr %s, i16 2
  store ptr %p, ptr %s
  store ptr %p2, ptr %s2
  %q = load ptr, ptr %s1, align 1
  ret ptr %q
}

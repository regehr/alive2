; ERROR: Value mismatch
define i64 @f(ptr %p) {
  %p1 = getelementptr i8, ptr %p, i64 8
  %a = load i64, ptr %p
  %b = load i64, ptr %p1
  ret i64 %a
}

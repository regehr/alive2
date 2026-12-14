; ldp with pre-indexing, of two D registers
define double @f(ptr %p) {
  %a = getelementptr i8, ptr %p, i64 8
  %b = getelementptr i8, ptr %p, i64 16
  %x = load double, ptr %a
  %y = load double, ptr %b
  %r = fsub double %x, %y
  ret double %r
}

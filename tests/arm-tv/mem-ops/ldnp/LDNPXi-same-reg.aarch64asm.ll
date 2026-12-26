; ERROR: a load pair with two identical destination registers is not supported
define i64 @f(ptr %p) {
  %q = getelementptr i8, ptr %p, i64 8
  %r = load i64, ptr %q
  ret i64 %r
}

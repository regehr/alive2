; CHECK: 1 incorrect transformations
;
; The base register holds %hi(y), not %hi(x).
@x = global i64 0
@y = global i64 0

define i64 @f() {
  %v = load i64, ptr @x
  store i64 1, ptr @y
  ret i64 %v
}

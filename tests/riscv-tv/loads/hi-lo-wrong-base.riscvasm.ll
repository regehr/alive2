; CHECK: 1 incorrect transformations
;
; The load takes its base from a1, but %hi(x) is in a0.
@x = global i64 0

define i64 @f() {
  %v = load i64, ptr @x
  ret i64 %v
}

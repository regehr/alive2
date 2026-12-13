; ERROR: we don't support arrays in return values yet
declare [2 x i32] @g()
define i32 @f() {
  %r = call [2 x i32] @g()
  %a = extractvalue [2 x i32] %r, 0
  ret i32 %a
}

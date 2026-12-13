; ERROR: we don't support structures in return values yet
declare {i32, i32} @g()
define i32 @f() {
  %r = call {i32, i32} @g()
  %a = extractvalue {i32, i32} %r, 0
  ret i32 %a
}

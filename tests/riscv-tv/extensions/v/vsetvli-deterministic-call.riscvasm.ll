; the same AVL and VLMAX give the same vl before and after a call
declare void @g()
define i64 @f(i64 %n) {
  call void @g()
  ret i64 0
}

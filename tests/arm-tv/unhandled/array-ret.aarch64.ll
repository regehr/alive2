; ERROR: we don't support arrays in return values yet
define [2 x i32] @f(i32 %x) {
  %a = insertvalue [2 x i32] poison, i32 %x, 0
  %b = insertvalue [2 x i32] %a, i32 %x, 1
  ret [2 x i32] %b
}

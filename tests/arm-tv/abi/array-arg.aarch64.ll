; ERROR: we don't support arrays in arguments yet
define i32 @f([2 x i32] %a) {
  %v = extractvalue [2 x i32] %a, 0
  ret i32 %v
}

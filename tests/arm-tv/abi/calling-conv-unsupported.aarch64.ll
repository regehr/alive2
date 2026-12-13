; ERROR: Only the C and fast calling conventions are supported
define preserve_mostcc i32 @f(i32 %a) {
  ret i32 %a
}

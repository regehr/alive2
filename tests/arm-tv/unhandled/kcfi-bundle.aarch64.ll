; ERROR: the "kcfi" operand bundle is not supported
define void @f(ptr %p) {
  call void %p() [ "kcfi"(i32 42) ]
  ret void
}

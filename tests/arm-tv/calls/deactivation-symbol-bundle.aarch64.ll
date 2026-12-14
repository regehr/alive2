; the deactivation-symbol operand bundle is ignored
@ds = external global i8
declare void @g(ptr)
define void @f(ptr %p) {
  notail call void @g(ptr %p) [ "deactivation-symbol"(ptr @ds) ]
  ret void
}

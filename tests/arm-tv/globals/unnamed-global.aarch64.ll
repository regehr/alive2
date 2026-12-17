; unnamed globals are named before codegen, so llc uses the same names
@0 = external global i32
define i32 @f() {
  %v = load i32, ptr @0
  ret i32 %v
}

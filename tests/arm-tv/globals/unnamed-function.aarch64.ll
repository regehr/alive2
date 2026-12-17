; unnamed globals are named before codegen, so llc uses the same names
declare i32 @0()
define i32 @f() {
  %v = call i32 @0()
  ret i32 %v
}

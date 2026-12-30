; A writable private global: the lifted code has to load from @A itself

@A = private global i32 7
define i32 @f() {
  %r = load i32, ptr @A
  ret i32 %r
}

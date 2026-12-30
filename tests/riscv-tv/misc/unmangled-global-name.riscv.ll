; \01 tells LLVM to use the rest of the name as is, so the symbol is foo

@"\01foo" = external dso_local global i32
define ptr @f() {
  ret ptr @"\01foo"
}

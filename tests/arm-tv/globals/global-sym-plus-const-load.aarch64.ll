; llc folds the offset into the symbol: ldr w0, [x8, :lo12:g+8]

@g = dso_local global [4 x i32] zeroinitializer

define i32 @f() {
  %v = load i32, ptr getelementptr (i8, ptr @g, i64 8)
  ret i32 %v
}

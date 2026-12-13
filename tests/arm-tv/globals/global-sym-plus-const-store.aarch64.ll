; llc folds the offset into the symbol: str w0, [x8, :lo12:g+12]

@g = dso_local global [4 x i32] zeroinitializer

define void @f(i32 %x) {
  store i32 %x, ptr getelementptr (i8, ptr @g, i64 12)
  ret void
}

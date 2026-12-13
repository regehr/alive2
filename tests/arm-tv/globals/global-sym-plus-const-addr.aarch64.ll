; llc folds the offset into the symbol: adrp x0, g+4; add x0, x0, :lo12:g+4

@g = dso_local global [2 x i32] zeroinitializer

define ptr @f() {
  ret ptr getelementptr (i8, ptr @g, i64 4)
}

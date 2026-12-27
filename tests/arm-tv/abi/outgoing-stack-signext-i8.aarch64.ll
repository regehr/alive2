; CHECK: 1 correct transformations

; llc stores only a byte; the rest of the stack slot is unspecified
declare void @g(i64, i64, i64, i64, i64, i64, i64, i64, i8 signext)
define void @f(i8 %x) {
  call void @g(i64 0, i64 0, i64 0, i64 0, i64 0, i64 0, i64 0, i64 0, i8 signext %x)
  ret void
}

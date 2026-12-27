; CHECK: 1 correct transformations

; llc sign-extends the i1 to a byte and stores only that
declare void @g(i64, i64, i64, i64, i64, i64, i64, i64, i1 signext)
define void @f(i1 %x) {
  call void @g(i64 0, i64 0, i64 0, i64 0, i64 0, i64 0, i64 0, i64 0, i1 signext %x)
  ret void
}

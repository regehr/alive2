; CHECK: 1 correct transformations

; llc stores only a halfword; the rest of the stack slot is unspecified
declare void @g(i64, i64, i64, i64, i64, i64, i64, i64, i16 zeroext)
define void @f(i16 %x) {
  call void @g(i64 0, i64 0, i64 0, i64 0, i64 0, i64 0, i64 0, i64 0, i16 zeroext %x)
  ret void
}

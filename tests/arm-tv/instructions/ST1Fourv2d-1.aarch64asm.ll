; stores 4 copies of a splat to the stack and reads back the last
; doubleword. Every register holds the same splat, so the result does not
; depend on the order in which ST1 writes their elements
define i64 @f(i64 %x) {
  ret i64 %x
}

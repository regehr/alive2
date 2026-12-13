; an i256 return goes through a caller-allocated buffer
; ERROR: Unsupported Function Return: a 256-bit value would be returned at INDIRECT r0
define i256 @f(i64 %b) {
  %r = zext i64 %b to i256
  ret i256 %r
}

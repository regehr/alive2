; CHECK: 1 correct transformations
;
; brev8 reverses the bits of each byte in place
define i64 @f(i64 %a) {
  %t = trunc i64 %a to i8
  %b = call i8 @llvm.bitreverse.i8(i8 %t)
  %r = zext i8 %b to i64
  ret i64 %r
}

; CHECK: 1 correct transformations
;
; clmulr is (clmul >> 63) | (clmulh << 1), checked on the source's clmul.i128
define i64 @f(i64 %a, i64 %b) {
  %x = zext i64 %a to i128
  %y = zext i64 %b to i128
  %m = call i128 @llvm.clmul.i128(i128 %x, i128 %y)
  %h = lshr i128 %m, 63
  %r = trunc i128 %h to i64
  ret i64 %r
}

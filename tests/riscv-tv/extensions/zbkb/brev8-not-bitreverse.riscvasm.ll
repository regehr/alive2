; CHECK: 1 incorrect transformations
;
; brev8 does not move bytes, so alone it is not a full bitreverse
define i64 @f(i64 %a) {
  %r = call i64 @llvm.bitreverse.i64(i64 %a)
  ret i64 %r
}

; sums every loaded element, so the result does not depend on how LD1
; distributes the elements among the registers
define i64 @f(ptr %p) {
  %v = load <4 x i64>, ptr %p, align 1
  %r = call i64 @llvm.vector.reduce.add.v4i64(<4 x i64> %v)
  ret i64 %r
}

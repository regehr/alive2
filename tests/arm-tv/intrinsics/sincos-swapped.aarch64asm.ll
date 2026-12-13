; CHECK: ERROR: Couldn't prove the correctness of the transformation

; the assembly passes the cosine's slot as sincos's sine pointer, and the
; sine's as its cosine pointer, so it computes cos(x) - sin(x)

define double @f(double %x) {
  %s = call double @llvm.sin.f64(double %x)
  %c = call double @llvm.cos.f64(double %x)
  %r = fsub double %s, %c
  ret double %r
}

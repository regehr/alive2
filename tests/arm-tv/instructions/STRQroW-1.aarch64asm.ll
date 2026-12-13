; the index is the constant -1, so that both the sign extension and the
; shift matter while the solver still sees a fixed address
define void @f(ptr %p, <2 x i64> %v) {
  %q = getelementptr <2 x i64>, ptr %p, i64 -1
  store <2 x i64> %v, ptr %q, align 1
  ret void
}

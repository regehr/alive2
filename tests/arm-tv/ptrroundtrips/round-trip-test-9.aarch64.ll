; TEST-ARGS: -terse -test-replace-ptrtoint
; a round trip on vectors of pointers collapses into a vector gep. this used
; to crash, by asking a vector type for its integer bit width
; CHECK: getelementptr i8, <2 x ptr> %p, <2 x i64> %x
; CHECK-NOT: inttoptr
; CHECK-NOT: ptrtoint
define <2 x ptr> @f(<2 x ptr> %p, <2 x i64> %x) {
  %i = ptrtoint <2 x ptr> %p to <2 x i64>
  %a = add <2 x i64> %i, %x
  %q = inttoptr <2 x i64> %a to <2 x ptr>
  ret <2 x ptr> %q
}

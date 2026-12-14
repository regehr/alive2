; vector integer remainder; division by zero is UB in the source, so the
; RISC-V results for it are not checked
define void @test(ptr %dst, ptr %pa, ptr %pb, i64 %x) {
  %a = load <2 x i8>, ptr %pa, align 1
  %b = load <2 x i8>, ptr %pb, align 1
  %xt = trunc i64 %x to i8
  %xi = insertelement <2 x i8> poison, i8 %xt, i64 0
  %xs = shufflevector <2 x i8> %xi, <2 x i8> poison, <2 x i32> zeroinitializer
  %r0 = urem <2 x i8> %a, %b
  %p0 = getelementptr i8, ptr %dst, i64 0
  store <2 x i8> %r0, ptr %p0, align 1
  %r1 = urem <2 x i8> %a, %xs
  %p1 = getelementptr i8, ptr %dst, i64 2
  store <2 x i8> %r1, ptr %p1, align 1
  %r2 = srem <2 x i8> %a, %xs
  %p2 = getelementptr i8, ptr %dst, i64 4
  store <2 x i8> %r2, ptr %p2, align 1
  ret void
}

; vwredsum.vs sign-extends the elements of vs2 and adds them to the
; 2*SEW-wide vs1[0]
define void @test(ptr %dst, ptr %pa, ptr %pw) {
  %a = load <2 x i16>, ptr %pa, align 2
  %w = load i32, ptr %pw, align 4
  %e = sext <2 x i16> %a to <2 x i32>
  %s = call i32 @llvm.vector.reduce.add.v2i32(<2 x i32> %e)
  %r = add i32 %s, %w
  store i32 %r, ptr %dst, align 4
  ret void
}

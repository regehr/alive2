; INT_MIN / -1 is UB in an enabled lane

define i8 @src(i8 %x) {
  %i = insertelement <2 x i8> poison, i8 %x, i64 0
  %s = shufflevector <2 x i8> %i, <2 x i8> poison, <2 x i32> zeroinitializer
  %r = call <2 x i8> @llvm.vp.sdiv.v2i8(<2 x i8> %s, <2 x i8> splat (i8 -1), <2 x i1> <i1 true, i1 false>, i32 2)
  ret i8 %x
}

define i8 @tgt(i8 %x) {
  %c = icmp ne i8 %x, -128
  call void @llvm.assume(i1 %c)
  ret i8 %x
}

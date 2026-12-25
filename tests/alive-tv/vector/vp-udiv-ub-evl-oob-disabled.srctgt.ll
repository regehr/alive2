; disabled lanes are not divided if evl is too large

define i8 @src(i8 %x) {
  %i = insertelement <2 x i8> poison, i8 %x, i64 0
  %s = shufflevector <2 x i8> %i, <2 x i8> poison, <2 x i32> zeroinitializer
  %r = call <2 x i8> @llvm.vp.udiv.v2i8(<2 x i8> splat (i8 8), <2 x i8> %s, <2 x i1> zeroinitializer, i32 3)
  ret i8 %x
}

define i8 @tgt(i8 %x) {
  %c = icmp ne i8 %x, 0
  call void @llvm.assume(i1 %c)
  ret i8 %x
}

; ERROR: Source is more defined than target

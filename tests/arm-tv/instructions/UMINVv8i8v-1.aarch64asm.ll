define i8 @f(<8 x i8> %a) {
  %r = call i8 @llvm.vector.reduce.umin.v8i8(<8 x i8> %a)
  ret i8 %r
}

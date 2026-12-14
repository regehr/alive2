; sshll2 sign-extends the upper half of the source and shifts it left
define <2 x i64> @f(<4 x i32> %a) {
  %h = shufflevector <4 x i32> %a, <4 x i32> poison, <2 x i32> <i32 2, i32 3>
  %x = sext <2 x i32> %h to <2 x i64>
  %r = shl <2 x i64> %x, splat (i64 7)
  ret <2 x i64> %r
}

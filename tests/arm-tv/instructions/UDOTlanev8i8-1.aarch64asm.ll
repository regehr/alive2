; udot by element on the 64-bit form, group Vm.4b[3]
define <2 x i32> @f(<2 x i32> %acc, <8 x i8> %n, <16 x i8> %mv) "target-features"="+dotprod" {
  %m = shufflevector <16 x i8> %mv, <16 x i8> poison, <8 x i32> <i32 12, i32 13, i32 14, i32 15, i32 12, i32 13, i32 14, i32 15>
  %nw = zext <8 x i8> %n to <8 x i32>
  %mw = zext <8 x i8> %m to <8 x i32>
  %p = mul <8 x i32> %nw, %mw
  %g0 = shufflevector <8 x i32> %p, <8 x i32> poison, <2 x i32> <i32 0, i32 4>
  %s0 = add <2 x i32> %acc, %g0
  %g1 = shufflevector <8 x i32> %p, <8 x i32> poison, <2 x i32> <i32 1, i32 5>
  %s1 = add <2 x i32> %s0, %g1
  %g2 = shufflevector <8 x i32> %p, <8 x i32> poison, <2 x i32> <i32 2, i32 6>
  %s2 = add <2 x i32> %s1, %g2
  %g3 = shufflevector <8 x i32> %p, <8 x i32> poison, <2 x i32> <i32 3, i32 7>
  %s3 = add <2 x i32> %s2, %g3
  ret <2 x i32> %s3
}

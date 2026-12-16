; sdot by element: every lane uses the 4-byte group Vm.4b[2]
; Vm is the constant -128 so the solver finishes; Vd and Vn are symbolic
define <4 x i32> @f(<4 x i32> %acc, <16 x i8> %n) "target-features"="+dotprod" {
  %m = shufflevector <16 x i8> <i8 -128, i8 -128, i8 -128, i8 -128, i8 -128, i8 -128, i8 -128, i8 -128, i8 -128, i8 -128, i8 -128, i8 -128, i8 -128, i8 -128, i8 -128, i8 -128>, <16 x i8> poison, <16 x i32> <i32 8, i32 9, i32 10, i32 11, i32 8, i32 9, i32 10, i32 11, i32 8, i32 9, i32 10, i32 11, i32 8, i32 9, i32 10, i32 11>
  %nw = sext <16 x i8> %n to <16 x i32>
  %mw = sext <16 x i8> %m to <16 x i32>
  %p = mul <16 x i32> %nw, %mw
  %g0 = shufflevector <16 x i32> %p, <16 x i32> poison, <4 x i32> <i32 0, i32 4, i32 8, i32 12>
  %s0 = add <4 x i32> %acc, %g0
  %g1 = shufflevector <16 x i32> %p, <16 x i32> poison, <4 x i32> <i32 1, i32 5, i32 9, i32 13>
  %s1 = add <4 x i32> %s0, %g1
  %g2 = shufflevector <16 x i32> %p, <16 x i32> poison, <4 x i32> <i32 2, i32 6, i32 10, i32 14>
  %s2 = add <4 x i32> %s1, %g2
  %g3 = shufflevector <16 x i32> %p, <16 x i32> poison, <4 x i32> <i32 3, i32 7, i32 11, i32 15>
  %s3 = add <4 x i32> %s2, %g3
  ret <4 x i32> %s3
}

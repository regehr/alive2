; scalar sqrdmlah by element on s registers; Vm is read as a 128-bit
; register, but only its low two lanes are passed in
define <2 x i32> @f(<2 x i32> %d, <2 x i32> %a, <2 x i32> %b) "target-features"="+rdm" {
  %bl = extractelement <2 x i32> %b, i64 1
  %bi = insertelement <2 x i32> poison, i32 %bl, i64 0
  %bs = shufflevector <2 x i32> %bi, <2 x i32> poison, <2 x i32> zeroinitializer
  %dw = sext <2 x i32> %d to <2 x i67>
  %acc = shl <2 x i67> %dw, <i67 32, i67 32>
  %am = sext <2 x i32> %a to <2 x i64>
  %bm = sext <2 x i32> %bs to <2 x i64>
  %pm = mul <2 x i64> %am, %bm
  %pw = sext <2 x i64> %pm to <2 x i67>
  %p2 = add <2 x i67> %pw, %pw
  %s = add <2 x i67> %acc, %p2
  %r = add <2 x i67> %s, <i67 2147483648, i67 2147483648>
  %h = ashr <2 x i67> %r, <i67 32, i67 32>
  %c1 = call <2 x i67> @llvm.smin.v2i67(<2 x i67> %h, <2 x i67> <i67 2147483647, i67 2147483647>)
  %c2 = call <2 x i67> @llvm.smax.v2i67(<2 x i67> %c1, <2 x i67> <i67 -2147483648, i67 -2147483648>)
  %t = trunc <2 x i67> %c2 to <2 x i32>
  %t0 = extractelement <2 x i32> %t, i64 0
  %res = insertelement <2 x i32> zeroinitializer, i32 %t0, i64 0
  ret <2 x i32> %res
}

declare <2 x i67> @llvm.smax.v2i67(<2 x i67>, <2 x i67>)
declare <2 x i67> @llvm.smin.v2i67(<2 x i67>, <2 x i67>)

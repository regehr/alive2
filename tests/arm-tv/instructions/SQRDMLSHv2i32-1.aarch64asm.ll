; sqrdmlsh on 32-bit lanes
; Vm is the constant INT32_MIN so the solver finishes; Vd and Vn are symbolic
define <2 x i32> @f(<2 x i32> %d, <2 x i32> %a) "target-features"="+rdm" {
  %dw = sext <2 x i32> %d to <2 x i67>
  %acc = shl <2 x i67> %dw, <i67 32, i67 32>
  %am = sext <2 x i32> %a to <2 x i64>
  %bm = sext <2 x i32> <i32 -2147483648, i32 -2147483648> to <2 x i64>
  %pm = mul <2 x i64> %am, %bm
  %pw = sext <2 x i64> %pm to <2 x i67>
  %p2 = add <2 x i67> %pw, %pw
  %s = sub <2 x i67> %acc, %p2
  %r = add <2 x i67> %s, <i67 2147483648, i67 2147483648>
  %h = ashr <2 x i67> %r, <i67 32, i67 32>
  %c1 = call <2 x i67> @llvm.smin.v2i67(<2 x i67> %h, <2 x i67> <i67 2147483647, i67 2147483647>)
  %c2 = call <2 x i67> @llvm.smax.v2i67(<2 x i67> %c1, <2 x i67> <i67 -2147483648, i67 -2147483648>)
  %t = trunc <2 x i67> %c2 to <2 x i32>
  ret <2 x i32> %t
}

declare <2 x i67> @llvm.smax.v2i67(<2 x i67>, <2 x i67>)
declare <2 x i67> @llvm.smin.v2i67(<2 x i67>, <2 x i67>)

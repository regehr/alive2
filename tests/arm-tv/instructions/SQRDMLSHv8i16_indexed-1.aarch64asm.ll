; sqrdmlsh by element: Vd = sat(((Vd << 16) - 2*Vn*Vm.h[5] + (1 << 15)) >> 16)
; Vm is the constant -32768 so the solver finishes; Vd and Vn are symbolic
define <8 x i16> @f(<8 x i16> %d, <8 x i16> %a) "target-features"="+rdm" {
  %bl = extractelement <8 x i16> <i16 -32768, i16 -32768, i16 -32768, i16 -32768, i16 -32768, i16 -32768, i16 -32768, i16 -32768>, i64 5
  %bi = insertelement <8 x i16> poison, i16 %bl, i64 0
  %bs = shufflevector <8 x i16> %bi, <8 x i16> poison, <8 x i32> zeroinitializer
  %dw = sext <8 x i16> %d to <8 x i35>
  %acc = shl <8 x i35> %dw, <i35 16, i35 16, i35 16, i35 16, i35 16, i35 16, i35 16, i35 16>
  %am = sext <8 x i16> %a to <8 x i32>
  %bm = sext <8 x i16> %bs to <8 x i32>
  %pm = mul <8 x i32> %am, %bm
  %pw = sext <8 x i32> %pm to <8 x i35>
  %p2 = add <8 x i35> %pw, %pw
  %s = sub <8 x i35> %acc, %p2
  %r = add <8 x i35> %s, <i35 32768, i35 32768, i35 32768, i35 32768, i35 32768, i35 32768, i35 32768, i35 32768>
  %h = ashr <8 x i35> %r, <i35 16, i35 16, i35 16, i35 16, i35 16, i35 16, i35 16, i35 16>
  %c1 = call <8 x i35> @llvm.smin.v8i35(<8 x i35> %h, <8 x i35> <i35 32767, i35 32767, i35 32767, i35 32767, i35 32767, i35 32767, i35 32767, i35 32767>)
  %c2 = call <8 x i35> @llvm.smax.v8i35(<8 x i35> %c1, <8 x i35> <i35 -32768, i35 -32768, i35 -32768, i35 -32768, i35 -32768, i35 -32768, i35 -32768, i35 -32768>)
  %t = trunc <8 x i35> %c2 to <8 x i16>
  ret <8 x i16> %t
}

declare <8 x i35> @llvm.smax.v8i35(<8 x i35>, <8 x i35>)
declare <8 x i35> @llvm.smin.v8i35(<8 x i35>, <8 x i35>)

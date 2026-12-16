; sqrdmlah: Vd = sat(((Vd << 16) + 2*Vn*Vm + (1 << 15)) >> 16)
; Vm is the constant -32768 so the solver finishes; Vd and Vn are symbolic
define <4 x i16> @f(<4 x i16> %d, <4 x i16> %a) "target-features"="+rdm" {
  %dw = sext <4 x i16> %d to <4 x i35>
  %acc = shl <4 x i35> %dw, <i35 16, i35 16, i35 16, i35 16>
  %am = sext <4 x i16> %a to <4 x i32>
  %bm = sext <4 x i16> <i16 -32768, i16 -32768, i16 -32768, i16 -32768> to <4 x i32>
  %pm = mul <4 x i32> %am, %bm
  %pw = sext <4 x i32> %pm to <4 x i35>
  %p2 = add <4 x i35> %pw, %pw
  %s = add <4 x i35> %acc, %p2
  %r = add <4 x i35> %s, <i35 32768, i35 32768, i35 32768, i35 32768>
  %h = ashr <4 x i35> %r, <i35 16, i35 16, i35 16, i35 16>
  %c1 = call <4 x i35> @llvm.smin.v4i35(<4 x i35> %h, <4 x i35> <i35 32767, i35 32767, i35 32767, i35 32767>)
  %c2 = call <4 x i35> @llvm.smax.v4i35(<4 x i35> %c1, <4 x i35> <i35 -32768, i35 -32768, i35 -32768, i35 -32768>)
  %t = trunc <4 x i35> %c2 to <4 x i16>
  ret <4 x i16> %t
}

declare <4 x i35> @llvm.smax.v4i35(<4 x i35>, <4 x i35>)
declare <4 x i35> @llvm.smin.v4i35(<4 x i35>, <4 x i35>)

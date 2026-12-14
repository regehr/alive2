; CHECK: 1 correct transformations
define float @f(i64 %x) {
  %c = sitofp i64 %x to float
  %r = fmul float %c, 0x3BF0000000000000
  ret float %r
}

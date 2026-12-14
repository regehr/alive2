; CHECK: 1 correct transformations
define float @f(i32 %x) {
  %c = uitofp i32 %x to float
  %r = fmul float %c, 0x3DF0000000000000
  ret float %r
}

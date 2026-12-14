; CHECK: 1 correct transformations
define float @f(i32 %x) {
  %r = uitofp i32 %x to float
  ret float %r
}

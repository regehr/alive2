; CHECK: 1 correct transformations
define half @f(i32 %x) {
  %r = sitofp i32 %x to half
  ret half %r
}

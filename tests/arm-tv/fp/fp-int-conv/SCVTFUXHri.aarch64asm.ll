; CHECK: 1 correct transformations
define half @f(i64 %x) {
  %r = sitofp i64 %x to half
  ret half %r
}

define half @f(i32 %a) {
  %r = sitofp i32 %a to half
  ret half %r
}

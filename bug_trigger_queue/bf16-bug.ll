define bfloat @f(i32 %a) {
  %r = sitofp i32 %a to bfloat
  ret bfloat %r
}

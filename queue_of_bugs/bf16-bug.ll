; Already reported: https://github.com/llvm/llvm-project/issues/234116

define bfloat @f(i32 %a) {
  %r = sitofp i32 %a to bfloat
  ret bfloat %r
}

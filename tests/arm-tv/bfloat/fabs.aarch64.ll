declare bfloat @llvm.fabs.bf16(bfloat)
define bfloat @f(bfloat %a) {
  %r = call bfloat @llvm.fabs.bf16(bfloat %a)
  ret bfloat %r
}

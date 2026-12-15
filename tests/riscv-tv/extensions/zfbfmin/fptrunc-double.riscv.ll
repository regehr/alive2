; llc rounds to odd at single precision, then uses fcvt.bf16.s
define bfloat @f(double %x) "target-features"="+zfbfmin" {
  %r = fptrunc double %x to bfloat
  ret bfloat %r
}

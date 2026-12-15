define half @f(double %x) "target-features"="+fullfp16" {
  %r = fptrunc double %x to half
  ret half %r
}

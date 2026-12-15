define half @f(half %x, half %y) "target-features"="+fullfp16" {
  %m = fmul half %x, %y
  %r = fneg half %m
  ret half %r
}

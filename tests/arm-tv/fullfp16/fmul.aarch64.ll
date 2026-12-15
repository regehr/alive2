define half @f(half %x, half %y) "target-features"="+fullfp16" {
  %r = fmul half %x, %y
  ret half %r
}

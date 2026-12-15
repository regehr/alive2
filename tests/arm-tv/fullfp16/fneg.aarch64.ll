define half @f(half %x) "target-features"="+fullfp16" {
  %r = fneg half %x
  ret half %r
}

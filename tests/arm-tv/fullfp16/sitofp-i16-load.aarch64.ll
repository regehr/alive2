define half @f(ptr %p) "target-features"="+fullfp16" {
  %x = load i16, ptr %p
  %r = sitofp i16 %x to half
  ret half %r
}

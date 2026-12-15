define half @f(ptr %p) "target-features"="+fullfp16" {
  %x = load i16, ptr %p
  %r = uitofp i16 %x to half
  ret half %r
}

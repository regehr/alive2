define half @f(i64 %x) "target-features"="+fullfp16" {
  %r = uitofp i64 %x to half
  ret half %r
}

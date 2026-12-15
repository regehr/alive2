define half @f(i32 %x) "target-features"="+fullfp16" {
  %r = sitofp i32 %x to half
  ret half %r
}

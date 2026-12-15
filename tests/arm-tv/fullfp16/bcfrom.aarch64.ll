define half @f(i16 %x) "target-features"="+fullfp16" {
  %r = bitcast i16 %x to half
  ret half %r
}

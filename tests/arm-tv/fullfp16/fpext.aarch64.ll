define float @f(half %x) "target-features"="+fullfp16" {
  %r = fpext half %x to float
  ret float %r
}

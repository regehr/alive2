define float @f(<2 x float> %x) "target-features"="+fullfp16" {
  %a = extractelement <2 x float> %x, i64 0
  %b = extractelement <2 x float> %x, i64 1
  %r = fadd float %a, %b
  ret float %r
}

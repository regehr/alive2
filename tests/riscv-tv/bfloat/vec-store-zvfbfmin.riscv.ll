define void @f(ptr %p, <8 x bfloat> %a) "target-features"="+zvfbfmin" {
  store <8 x bfloat> %a, ptr %p
  ret void
}

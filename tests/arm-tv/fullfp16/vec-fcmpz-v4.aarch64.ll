define <4 x i16> @f(<4 x half> %x) "target-features"="+fullfp16" {
  %r = fcmp ogt <4 x half> %x, zeroinitializer
  %s = sext <4 x i1> %r to <4 x i16>
  ret <4 x i16> %s
}

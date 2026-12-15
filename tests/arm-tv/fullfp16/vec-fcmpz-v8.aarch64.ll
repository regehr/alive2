define <8 x i16> @f(<8 x half> %x) "target-features"="+fullfp16" {
  %r = fcmp ogt <8 x half> %x, zeroinitializer
  %s = sext <8 x i1> %r to <8 x i16>
  ret <8 x i16> %s
}

define <8 x half> @f() "target-features"="+fullfp16" {
  ret <8 x half> splat (half 0xH3C00)
}

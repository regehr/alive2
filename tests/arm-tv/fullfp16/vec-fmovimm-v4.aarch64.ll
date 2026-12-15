define <4 x half> @f() "target-features"="+fullfp16" {
  ret <4 x half> splat (half 0xH3C00)
}

; 2^-16, a subnormal half: fli.h entry 2
define half @f() "target-features"="+zfh,+zfa" {
  ret half 0xH0100
}

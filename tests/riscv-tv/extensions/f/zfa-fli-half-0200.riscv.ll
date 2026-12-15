; 2^-15, a subnormal half: fli.h entry 3
define half @f() "target-features"="+zfh,+zfa" {
  ret half 0xH0200
}

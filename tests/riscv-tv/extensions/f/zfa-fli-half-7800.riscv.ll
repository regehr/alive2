; 2^15: fli.h entry 28
define half @f() "target-features"="+zfh,+zfa" {
  ret half 0xH7800
}

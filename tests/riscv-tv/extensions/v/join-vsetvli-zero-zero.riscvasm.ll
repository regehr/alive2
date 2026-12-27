; vsetvli zero, zero is allowed if VLMAX stays the same on every path
define i64 @f(i64 %d, i64 %c) {
  ret i64 4
}

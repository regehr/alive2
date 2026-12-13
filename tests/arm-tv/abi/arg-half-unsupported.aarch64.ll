; ERROR: only float and double supported (not bfloat, half, fp128, etc.)
define half @f(half %x) {
  ret half %x
}

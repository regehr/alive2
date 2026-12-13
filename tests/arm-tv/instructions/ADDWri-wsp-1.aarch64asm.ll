; mov w0, wsp (an alias of add w0, wsp, #0) reads the low half of sp
define i32 @f() {
  ret i32 0
}

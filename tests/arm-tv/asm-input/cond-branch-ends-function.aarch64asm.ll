; ERROR: Assembly falls through past the end of the function
; with no .size directive after it, the conditional branch ends the last block
define void @f(i32 %x) {
  ret void
}

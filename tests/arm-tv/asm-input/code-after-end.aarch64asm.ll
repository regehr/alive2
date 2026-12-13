; ERROR: code after the end of the function is not supported
;
; f ends at its .size; the ret after it used to be appended to f's code

define i64 @f(i64 %a) {
  %r = add i64 %a, 1
  ret i64 %r
}

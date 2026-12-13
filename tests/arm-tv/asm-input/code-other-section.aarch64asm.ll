; ERROR: code outside the function's section is not supported ('.text.other' rather than '.text')
;
; the add is placed in another section, so it isn't executed: f returns
; %a. it used to be lifted as if it were in line

define i64 @f(i64 %a) {
  %r = add i64 %a, 1
  ret i64 %r
}

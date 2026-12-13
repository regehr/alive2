; ERROR: code outside the function's section is not supported ('.text' subsection 1 rather than '.text')
;
; subsection 1 is laid out after subsection 0, so the add isn't executed

define i64 @f(i64 %a) {
  %r = add i64 %a, 1
  ret i64 %r
}

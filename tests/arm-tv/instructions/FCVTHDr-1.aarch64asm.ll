; ERROR: only float and double supported (not bfloat, half, fp128, etc.)
; the lifter rejects fcvt to or from half precision. The source can't
; mention half itself (checkTypeSupport would reject it before lifting
; starts), so it is only a placeholder
define double @f(double %a) {
  ret double %a
}

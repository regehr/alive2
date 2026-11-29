; cf: c.fld only encodes f8-f15 and x8-x15
define double @f(ptr %p) {
  %r = call double asm "c.fld $0, 0($1)", "=^cf,^cr"(ptr %p)
  ret double %r
}

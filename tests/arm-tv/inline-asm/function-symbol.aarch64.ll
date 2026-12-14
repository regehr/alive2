; the asm takes the address of a function, which it names itself
declare void @g()
define ptr @f() {
  %r = call ptr asm "adrp $0, g\0Aadd $0, $0, :lo12:g", "=r"()
  ret ptr %r
}

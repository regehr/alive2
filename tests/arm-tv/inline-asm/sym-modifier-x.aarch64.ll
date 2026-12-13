; the x modifier prints a symbol as is
@g = global i32 7
define ptr @f() {
  %r = call ptr asm "adrp $0, ${1:x}\0Aadd $0, $0, :lo12:${1:x}", "=r,S"(ptr @g)
  ret ptr %r
}

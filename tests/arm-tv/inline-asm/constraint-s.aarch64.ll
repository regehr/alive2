; s: a symbolic address, without an offset
@g = global i32 7
define ptr @f() {
  %r = call ptr asm "adrp $0, $1\0Aadd $0, $0, :lo12:$1", "=r,s"(ptr @g)
  ret ptr %r
}

; lla expands to auipc + addi with %pcrel_hi/%pcrel_lo
@g = global i32 7
define ptr @f() {
  %r = call ptr asm "lla $0, $1", "=r,S"(ptr @g)
  ret ptr %r
}

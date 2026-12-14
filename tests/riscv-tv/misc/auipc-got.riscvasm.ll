; ERROR: auipc without %pcrel_hi is not supported
@x = external global i32
define ptr @test() {
  ret ptr @x
}

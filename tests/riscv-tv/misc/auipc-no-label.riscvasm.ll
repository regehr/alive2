; ERROR: auipc without a label of its own is not supported
@x = external global i32
define ptr @test() {
  ret ptr @x
}

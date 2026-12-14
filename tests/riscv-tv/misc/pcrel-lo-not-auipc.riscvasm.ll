; ERROR: %pcrel_lo of something other than an earlier auipc's label is not supported
@x = external global i32
define ptr @test() {
  ret ptr @x
}

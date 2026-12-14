; ERROR: symbol operand without %lo is not supported
@x = external global i32
define ptr @test() {
  ret ptr @x
}

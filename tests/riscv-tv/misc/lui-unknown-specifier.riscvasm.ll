; ERROR: lui with %tprel_hi(x) is not supported
@x = external global i32
define void @test() {
  ret void
}

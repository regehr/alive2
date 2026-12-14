; XFAIL: ensure the specifier is set
; the error message for a specifier other than %hi asks MCAsmInfo for the
; specifier's name, which it does not have
@x = external global i32
define void @test() {
  ret void
}

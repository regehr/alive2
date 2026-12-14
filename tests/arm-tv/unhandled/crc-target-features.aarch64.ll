; CHECK: ERROR: Unsupported instruction: CRC32Brr

; llc honors the function's "target-features", so it emits crc32b; the
; assembly has to be parsed with those features too. this used to fail
; with "AsmParser failed". once CRC32 is lifted, this should verify

define i32 @f(i32 %a, i8 %b) "target-features"="+crc" {
  %e = zext i8 %b to i32
  %r = call i32 @llvm.aarch64.crc32b(i32 %a, i32 %e)
  ret i32 %r
}

declare i32 @llvm.aarch64.crc32b(i32, i32)

; CHECK: ERROR: Unsupported instruction: CRC32Brr

; as in crc-target-features, but CRC comes from "target-cpu", which llc
; also honors. this used to fail with "AsmParser failed". once CRC32 is
; lifted, this should verify

define i32 @f(i32 %a, i8 %b) "target-cpu"="cortex-a55" {
  %e = zext i8 %b to i32
  %r = call i32 @llvm.aarch64.crc32b(i32 %a, i32 %e)
  ret i32 %r
}

declare i32 @llvm.aarch64.crc32b(i32, i32)

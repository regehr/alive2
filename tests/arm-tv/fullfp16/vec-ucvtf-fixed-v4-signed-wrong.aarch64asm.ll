; CHECK: 1 incorrect transformations
; claims ucvtf gives scvtf's results: as unsigned, lane 0 is 65532, which
; becomes 16383.0, not -1.0
define i64 @f() "target-features"="+fullfp16" {
  ret i64 4179397630683560960
}

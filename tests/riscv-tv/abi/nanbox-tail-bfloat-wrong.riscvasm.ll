; CHECK: 1 incorrect transformations

declare i64 @consume(float, bfloat)

define i64 @nanbox_tail_bfloat_wrong(float noundef %first, i16 noundef zeroext %bits) {
  %value = bitcast i16 %bits to bfloat
  %result = tail call i64 @consume(float %first, bfloat %value)
  ret i64 %result
}

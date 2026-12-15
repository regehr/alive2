; Box the bfloat bits using an integer mask and a double-precision transfer.
define bfloat @nanbox_return_bfloat(i16 noundef zeroext %bits) {
  %value = bitcast i16 %bits to bfloat
  ret bfloat %value
}

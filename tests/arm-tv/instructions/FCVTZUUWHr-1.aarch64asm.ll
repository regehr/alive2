; fcvtzu w0, h0: saturating half -> u32 conversion, rounding toward zero.
; The source can't use half (checkTypeSupport rejects it), so it takes the
; half's bits and decodes them with integer arithmetic:
;   NaN -> 0, +inf -> 0xffffffff, negative or |x| < 1 -> 0,
;   otherwise (1024 | mantissa) scaled by 2^(exponent - 25)
define i32 @f(i16 %h) {
  %x = zext i16 %h to i32
  %s = lshr i32 %x, 15
  %e0 = lshr i32 %x, 10
  %e = and i32 %e0, 31
  %m = and i32 %x, 1023
  %sig = or i32 %m, 1024
  %shl = sub i32 %e, 25
  %shr = sub i32 25, %e
  %big = shl i32 %sig, %shl
  %small = lshr i32 %sig, %shr
  %ge25 = icmp uge i32 %e, 25
  %v = select i1 %ge25, i32 %big, i32 %small
  %lt15 = icmp ult i32 %e, 15
  %neg = icmp ne i32 %s, 0
  %zero = or i1 %lt15, %neg
  %fin = select i1 %zero, i32 0, i32 %v
  %special = icmp eq i32 %e, 31
  %mz = icmp eq i32 %m, 0
  %inf = select i1 %neg, i32 0, i32 -1
  %infv = select i1 %mz, i32 %inf, i32 0
  %r = select i1 %special, i32 %infv, i32 %fin
  ret i32 %r
}

/*
 * RISC-V cryptography beyond RVA23U64: Zbkx crossbar permutations and the
 * scalar cryptography instructions (Zknd, Zkne, Zknh, Zksed, Zksh) for
 * RV64. Each one follows the Sail code in the ISA manual's "Scalar
 * Cryptography Extensions" chapter; the helper functions it uses
 * (aes_sbox_fwd, aes_mixcolumn_fwd, aes_rv64_shiftrows_fwd, ...) are
 * defined in the Sail listing at the end of the vector cryptography chapter.
 */

#include "backend_tv/riscv2llvm.h"

#define GET_INSTRINFO_ENUM
#include "Target/RISCV/RISCVGenInstrInfo.inc"

using namespace std;
using namespace lifter;
using namespace llvm;

namespace {

// the S-boxes, copied from aes_sbox_fwd_table, aes_sbox_inv_table and
// sm4_sbox_table in the ISA manual
const uint8_t aesSboxFwd[256] = {
    0x63, 0x7c, 0x77, 0x7b, 0xf2, 0x6b, 0x6f, 0xc5, 0x30, 0x01, 0x67, 0x2b,
    0xfe, 0xd7, 0xab, 0x76, 0xca, 0x82, 0xc9, 0x7d, 0xfa, 0x59, 0x47, 0xf0,
    0xad, 0xd4, 0xa2, 0xaf, 0x9c, 0xa4, 0x72, 0xc0, 0xb7, 0xfd, 0x93, 0x26,
    0x36, 0x3f, 0xf7, 0xcc, 0x34, 0xa5, 0xe5, 0xf1, 0x71, 0xd8, 0x31, 0x15,
    0x04, 0xc7, 0x23, 0xc3, 0x18, 0x96, 0x05, 0x9a, 0x07, 0x12, 0x80, 0xe2,
    0xeb, 0x27, 0xb2, 0x75, 0x09, 0x83, 0x2c, 0x1a, 0x1b, 0x6e, 0x5a, 0xa0,
    0x52, 0x3b, 0xd6, 0xb3, 0x29, 0xe3, 0x2f, 0x84, 0x53, 0xd1, 0x00, 0xed,
    0x20, 0xfc, 0xb1, 0x5b, 0x6a, 0xcb, 0xbe, 0x39, 0x4a, 0x4c, 0x58, 0xcf,
    0xd0, 0xef, 0xaa, 0xfb, 0x43, 0x4d, 0x33, 0x85, 0x45, 0xf9, 0x02, 0x7f,
    0x50, 0x3c, 0x9f, 0xa8, 0x51, 0xa3, 0x40, 0x8f, 0x92, 0x9d, 0x38, 0xf5,
    0xbc, 0xb6, 0xda, 0x21, 0x10, 0xff, 0xf3, 0xd2, 0xcd, 0x0c, 0x13, 0xec,
    0x5f, 0x97, 0x44, 0x17, 0xc4, 0xa7, 0x7e, 0x3d, 0x64, 0x5d, 0x19, 0x73,
    0x60, 0x81, 0x4f, 0xdc, 0x22, 0x2a, 0x90, 0x88, 0x46, 0xee, 0xb8, 0x14,
    0xde, 0x5e, 0x0b, 0xdb, 0xe0, 0x32, 0x3a, 0x0a, 0x49, 0x06, 0x24, 0x5c,
    0xc2, 0xd3, 0xac, 0x62, 0x91, 0x95, 0xe4, 0x79, 0xe7, 0xc8, 0x37, 0x6d,
    0x8d, 0xd5, 0x4e, 0xa9, 0x6c, 0x56, 0xf4, 0xea, 0x65, 0x7a, 0xae, 0x08,
    0xba, 0x78, 0x25, 0x2e, 0x1c, 0xa6, 0xb4, 0xc6, 0xe8, 0xdd, 0x74, 0x1f,
    0x4b, 0xbd, 0x8b, 0x8a, 0x70, 0x3e, 0xb5, 0x66, 0x48, 0x03, 0xf6, 0x0e,
    0x61, 0x35, 0x57, 0xb9, 0x86, 0xc1, 0x1d, 0x9e, 0xe1, 0xf8, 0x98, 0x11,
    0x69, 0xd9, 0x8e, 0x94, 0x9b, 0x1e, 0x87, 0xe9, 0xce, 0x55, 0x28, 0xdf,
    0x8c, 0xa1, 0x89, 0x0d, 0xbf, 0xe6, 0x42, 0x68, 0x41, 0x99, 0x2d, 0x0f,
    0xb0, 0x54, 0xbb, 0x16};

const uint8_t aesSboxInv[256] = {
    0x52, 0x09, 0x6a, 0xd5, 0x30, 0x36, 0xa5, 0x38, 0xbf, 0x40, 0xa3, 0x9e,
    0x81, 0xf3, 0xd7, 0xfb, 0x7c, 0xe3, 0x39, 0x82, 0x9b, 0x2f, 0xff, 0x87,
    0x34, 0x8e, 0x43, 0x44, 0xc4, 0xde, 0xe9, 0xcb, 0x54, 0x7b, 0x94, 0x32,
    0xa6, 0xc2, 0x23, 0x3d, 0xee, 0x4c, 0x95, 0x0b, 0x42, 0xfa, 0xc3, 0x4e,
    0x08, 0x2e, 0xa1, 0x66, 0x28, 0xd9, 0x24, 0xb2, 0x76, 0x5b, 0xa2, 0x49,
    0x6d, 0x8b, 0xd1, 0x25, 0x72, 0xf8, 0xf6, 0x64, 0x86, 0x68, 0x98, 0x16,
    0xd4, 0xa4, 0x5c, 0xcc, 0x5d, 0x65, 0xb6, 0x92, 0x6c, 0x70, 0x48, 0x50,
    0xfd, 0xed, 0xb9, 0xda, 0x5e, 0x15, 0x46, 0x57, 0xa7, 0x8d, 0x9d, 0x84,
    0x90, 0xd8, 0xab, 0x00, 0x8c, 0xbc, 0xd3, 0x0a, 0xf7, 0xe4, 0x58, 0x05,
    0xb8, 0xb3, 0x45, 0x06, 0xd0, 0x2c, 0x1e, 0x8f, 0xca, 0x3f, 0x0f, 0x02,
    0xc1, 0xaf, 0xbd, 0x03, 0x01, 0x13, 0x8a, 0x6b, 0x3a, 0x91, 0x11, 0x41,
    0x4f, 0x67, 0xdc, 0xea, 0x97, 0xf2, 0xcf, 0xce, 0xf0, 0xb4, 0xe6, 0x73,
    0x96, 0xac, 0x74, 0x22, 0xe7, 0xad, 0x35, 0x85, 0xe2, 0xf9, 0x37, 0xe8,
    0x1c, 0x75, 0xdf, 0x6e, 0x47, 0xf1, 0x1a, 0x71, 0x1d, 0x29, 0xc5, 0x89,
    0x6f, 0xb7, 0x62, 0x0e, 0xaa, 0x18, 0xbe, 0x1b, 0xfc, 0x56, 0x3e, 0x4b,
    0xc6, 0xd2, 0x79, 0x20, 0x9a, 0xdb, 0xc0, 0xfe, 0x78, 0xcd, 0x5a, 0xf4,
    0x1f, 0xdd, 0xa8, 0x33, 0x88, 0x07, 0xc7, 0x31, 0xb1, 0x12, 0x10, 0x59,
    0x27, 0x80, 0xec, 0x5f, 0x60, 0x51, 0x7f, 0xa9, 0x19, 0xb5, 0x4a, 0x0d,
    0x2d, 0xe5, 0x7a, 0x9f, 0x93, 0xc9, 0x9c, 0xef, 0xa0, 0xe0, 0x3b, 0x4d,
    0xae, 0x2a, 0xf5, 0xb0, 0xc8, 0xeb, 0xbb, 0x3c, 0x83, 0x53, 0x99, 0x61,
    0x17, 0x2b, 0x04, 0x7e, 0xba, 0x77, 0xd6, 0x26, 0xe1, 0x69, 0x14, 0x63,
    0x55, 0x21, 0x0c, 0x7d};

const uint8_t sm4Sbox[256] = {
    0xd6, 0x90, 0xe9, 0xfe, 0xcc, 0xe1, 0x3d, 0xb7, 0x16, 0xb6, 0x14, 0xc2,
    0x28, 0xfb, 0x2c, 0x05, 0x2b, 0x67, 0x9a, 0x76, 0x2a, 0xbe, 0x04, 0xc3,
    0xaa, 0x44, 0x13, 0x26, 0x49, 0x86, 0x06, 0x99, 0x9c, 0x42, 0x50, 0xf4,
    0x91, 0xef, 0x98, 0x7a, 0x33, 0x54, 0x0b, 0x43, 0xed, 0xcf, 0xac, 0x62,
    0xe4, 0xb3, 0x1c, 0xa9, 0xc9, 0x08, 0xe8, 0x95, 0x80, 0xdf, 0x94, 0xfa,
    0x75, 0x8f, 0x3f, 0xa6, 0x47, 0x07, 0xa7, 0xfc, 0xf3, 0x73, 0x17, 0xba,
    0x83, 0x59, 0x3c, 0x19, 0xe6, 0x85, 0x4f, 0xa8, 0x68, 0x6b, 0x81, 0xb2,
    0x71, 0x64, 0xda, 0x8b, 0xf8, 0xeb, 0x0f, 0x4b, 0x70, 0x56, 0x9d, 0x35,
    0x1e, 0x24, 0x0e, 0x5e, 0x63, 0x58, 0xd1, 0xa2, 0x25, 0x22, 0x7c, 0x3b,
    0x01, 0x21, 0x78, 0x87, 0xd4, 0x00, 0x46, 0x57, 0x9f, 0xd3, 0x27, 0x52,
    0x4c, 0x36, 0x02, 0xe7, 0xa0, 0xc4, 0xc8, 0x9e, 0xea, 0xbf, 0x8a, 0xd2,
    0x40, 0xc7, 0x38, 0xb5, 0xa3, 0xf7, 0xf2, 0xce, 0xf9, 0x61, 0x15, 0xa1,
    0xe0, 0xae, 0x5d, 0xa4, 0x9b, 0x34, 0x1a, 0x55, 0xad, 0x93, 0x32, 0x30,
    0xf5, 0x8c, 0xb1, 0xe3, 0x1d, 0xf6, 0xe2, 0x2e, 0x82, 0x66, 0xca, 0x60,
    0xc0, 0x29, 0x23, 0xab, 0x0d, 0x53, 0x4e, 0x6f, 0xd5, 0xdb, 0x37, 0x45,
    0xde, 0xfd, 0x8e, 0x2f, 0x03, 0xff, 0x6a, 0x72, 0x6d, 0x6c, 0x5b, 0x51,
    0x8d, 0x1b, 0xaf, 0x92, 0xbb, 0xdd, 0xbc, 0x7f, 0x11, 0xd9, 0x5c, 0x41,
    0x1f, 0x10, 0x5a, 0xd8, 0x0a, 0xc1, 0x31, 0x88, 0xa5, 0xcd, 0x7b, 0xbd,
    0x2d, 0x74, 0xd0, 0x12, 0xb8, 0xe5, 0xb4, 0xb0, 0x89, 0x69, 0x97, 0x4a,
    0x0c, 0x96, 0x77, 0x7e, 0x65, 0xb9, 0xf1, 0x09, 0xc5, 0x6e, 0xc6, 0x84,
    0x18, 0xf0, 0x7d, 0xec, 0x3a, 0xdc, 0x4d, 0x20, 0x79, 0xee, 0x5f, 0x3e,
    0xd7, 0xcb, 0x39, 0x48};

} // namespace

// table[b] for each i8 lane of bytes (a vector of i8), as a lookup into a
// constant vector: Alive2 handles a symbolic extractelement index well
Value *riscv2llvm::sboxLookup(Value *bytes, const uint8_t *table) {
  SmallVector<Constant *, 256> elts;
  for (unsigned i = 0; i < 256; ++i)
    elts.push_back(ConstantInt::get(getIntTy(8), table[i]));
  auto tbl = ConstantVector::get(elts);
  auto vTy = cast<FixedVectorType>(bytes->getType());
  Value *res = getUndefVec(vTy->getNumElements(), 8);
  for (unsigned i = 0; i < vTy->getNumElements(); ++i) {
    auto idx = createZExt(createExtractElement(bytes, i), getIntTy(32));
    auto e = ExtractElementInst::Create(tbl, idx, nextName(), LLVMBB);
    res = createInsertElement(res, e, i);
  }
  return res;
}

Value *riscv2llvm::sboxLookup(Value *bytes, CryptoSbox box) {
  switch (box) {
  case CryptoSbox::AESFwd:
    return sboxLookup(bytes, aesSboxFwd);
  case CryptoSbox::AESInv:
    return sboxLookup(bytes, aesSboxInv);
  case CryptoSbox::SM4:
    return sboxLookup(bytes, sm4Sbox);
  }
  llvm_unreachable("bad sbox");
}

// xt2() from the Sail code, lane-wise on a vector of i8: multiplication by
// x in GF(2^8) modulo the AES polynomial. the Sail code selects between
// (v << 1) ^ 0x1b and v << 1 on the top bit of v; this ANDs 0x1b with the
// top bit smeared across the byte instead, which is the same function but
// keeps the SMT encoding small (as a select, vaesdm ran out of memory)
Value *riscv2llvm::aesXt2(Value *v) {
  unsigned n = cast<FixedVectorType>(v->getType())->getNumElements();
  auto shl = createRawShl(v, getElemSplat(n, 8, 1));
  auto red = createAnd(createRawAShr(v, getElemSplat(n, 8, 7)),
                       getElemSplat(n, 8, 0x1b));
  return createXor(shl, red);
}

// gfmul(x, c) from the Sail code, for a constant 4-bit c
Value *riscv2llvm::aesGFMul(Value *v, unsigned c) {
  Value *res = nullptr, *p = v;
  for (unsigned bit = 0; bit < 4; ++bit) {
    if (c & (1u << bit))
      res = res ? createXor(res, p) : p;
    if (bit < 3)
      p = aesXt2(p);
  }
  assert(res);
  return res;
}

// aes_mixcolumn_fwd or aes_mixcolumn_inv applied to each 32-bit column of
// bytes, a vector of 4k x i8 whose lanes s0..s3 of each column are its
// bytes from least to most significant. both are circulant: output byte i
// is a fixed combination of s(i), s(i+1), s(i+2), s(i+3) (indexes mod 4),
// with coefficients {2, 3, 1, 1} forward and {e, b, d, 9} inverse
Value *riscv2llvm::aesMixColumns(Value *bytes, bool inverse) {
  unsigned n = cast<FixedVectorType>(bytes->getType())->getNumElements();
  assert(n % 4 == 0);
  auto rot = [&](unsigned k) {
    SmallVector<int, 16> mask;
    for (unsigned i = 0; i < n; ++i)
      mask.push_back((i & ~3u) + ((i + k) & 3u));
    return createShuffleVector(bytes, mask);
  };
  static const unsigned fwd[4] = {2, 3, 1, 1}, inv[4] = {0xe, 0xb, 0xd, 0x9};
  const unsigned *coef = inverse ? inv : fwd;
  Value *res = nullptr;
  for (unsigned k = 0; k < 4; ++k) {
    auto term = aesGFMul(k == 0 ? bytes : rot(k), coef[k]);
    res = res ? createXor(res, term) : term;
  }
  return res;
}

// XPERM8, XPERM4 (Zbkx): rs1 is a table of 8 bytes or 16 nibbles and each
// byte or nibble of rs2 an index into it; an index past the end of the
// table selects zero (only possible for bytes)
void riscv2llvm::liftXperm(unsigned opcode) {
  bool isByte = opcode == RISCV::XPERM8;
  unsigned w = isByte ? 8 : 4, n = 64 / w;
  auto tbl = readFromRegOperand(1);
  auto idx = readFromRegOperand(2);
  auto mask = getUnsignedIntConst((1ULL << w) - 1, 64);
  Value *res = getUnsignedIntConst(0, 64);
  for (unsigned i = 0; i < n; ++i) {
    auto ix =
        createAnd(createRawLShr(idx, getUnsignedIntConst(i * w, 64)), mask);
    // a byte index can be up to 255, and an LLVM shift by 64 or more is
    // poison, so mask the amount; out-of-range indexes are zeroed below
    auto amt = createMul(ix, getUnsignedIntConst(w, 64));
    Value *elt = createAnd(
        createRawLShr(tbl, createAnd(amt, getUnsignedIntConst(63, 64))), mask);
    if (isByte) {
      auto inRange = createICmp(ICmpInst::ICMP_ULT, ix,
                                getUnsignedIntConst(8, 64));
      elt = createSelect(inRange, elt, getUnsignedIntConst(0, 64));
    }
    res = createOr(res, createRawShl(elt, getUnsignedIntConst(i * w, 64)));
  }
  updateOutputReg(res);
}

// AES64ES, AES64ESM, AES64DS, AES64DSM (Zkne, Zknd): half of a round of
// AES on the state held in rs1 (low half) and rs2 (high half):
// ShiftRows (forward or inverse) selects 8 of the 16 bytes, SubBytes maps
// them through the S-box and, for the middle-round forms, MixColumns
// mixes each of the two 32-bit columns
void riscv2llvm::liftAES64Round(unsigned opcode) {
  bool decrypt = opcode == RISCV::AES64DS || opcode == RISCV::AES64DSM;
  bool middle = opcode == RISCV::AES64ESM || opcode == RISCV::AES64DSM;
  auto vTy = getVecTy(8, 8);
  auto rs1 = createBitCast(readFromRegOperand(1), vTy);
  auto rs2 = createBitCast(readFromRegOperand(2), vTy);
  // aes_rv64_shiftrows_fwd and _inv, byte 0 first; lanes 8-15 are rs2's
  static const int fwdMask[8] = {0, 5, 10, 15, 4, 9, 14, 3};
  static const int invMask[8] = {0, 13, 10, 7, 4, 1, 14, 11};
  auto sr = createShuffleVector(rs1, rs2, decrypt ? invMask : fwdMask);
  Value *res =
      sboxLookup(sr, decrypt ? CryptoSbox::AESInv : CryptoSbox::AESFwd);
  if (middle)
    res = aesMixColumns(res, /*inverse=*/decrypt);
  updateOutputReg(createBitCast(res, getIntTy(64)));
}

// AES64IM (Zknd): inverse MixColumns on the two columns in rs1
void riscv2llvm::liftAES64IM() {
  auto v = createBitCast(readFromRegOperand(1), getVecTy(8, 8));
  updateOutputReg(
      createBitCast(aesMixColumns(v, /*inverse=*/true), getIntTy(64)));
}

// AES64KS1I (Zkne, Zknd): RotWord (skipped for rnum 10), SubWord and the
// round constant applied to the high word of rs1, in both halves of rd.
// rnum 11-15 is reserved (the assembler rejects it)
void riscv2llvm::liftAES64KS1I() {
  auto rnum = getImm(2);
  if (rnum > 10) {
    *out << "\nERROR: reserved aes64ks1i round number\n\n";
    exit(-1);
  }
  static const uint32_t rcon[11] = {0x01, 0x02, 0x04, 0x08, 0x10, 0x20,
                                    0x40, 0x80, 0x1b, 0x36, 0x00};
  auto i32 = getIntTy(32);
  auto rs1 = readFromRegOperand(1);
  Value *w =
      createTrunc(createRawLShr(rs1, getUnsignedIntConst(32, 64)), i32);
  if (rnum != 10)
    w = createFShr(w, w, getUnsignedIntConst(8, 32));
  auto sub = createBitCast(
      sboxLookup(createBitCast(w, getVecTy(8, 4)), CryptoSbox::AESFwd), i32);
  auto x = createZExt(createXor(sub, getUnsignedIntConst(rcon[rnum], 32)),
                      getIntTy(64));
  updateOutputReg(createOr(x, createRawShl(x, getUnsignedIntConst(32, 64))));
}

// AES64KS2 (Zkne, Zknd): w0 = rs1[63:32] ^ rs2[31:0], w1 = w0 ^ rs2[63:32]
void riscv2llvm::liftAES64KS2() {
  auto rs1 = readFromRegOperand(1);
  auto rs2 = readFromRegOperand(2);
  auto c32 = getUnsignedIntConst(32, 64);
  auto lo32 = getUnsignedIntConst(0xffffffffULL, 64);
  auto w0 = createAnd(createXor(createRawLShr(rs1, c32), rs2), lo32);
  auto w1 = createXor(w0, createRawLShr(rs2, c32));
  updateOutputReg(createOr(createRawShl(w1, c32), w0));
}

// SHA256SIG0/SIG1/SUM0/SUM1, SHA512SIG0/SIG1/SUM0/SUM1 (Zknh) and
// SM3P0/P1 (Zksh): XORs of rotations and shifts. the 32-bit ones read the
// low word of rs1 and sign-extend the result
void riscv2llvm::liftCryptoSigma(unsigned opcode) {
  struct Spec {
    unsigned w;
    int r[3]; // rotate right by r; 0 = unused; negative = shift right by -r
    bool keepInput; // also XOR in the input (SM3)
  };
  Spec s;
  switch (opcode) {
  case RISCV::SHA256SIG0:
    s = {32, {7, 18, -3}, false};
    break;
  case RISCV::SHA256SIG1:
    s = {32, {17, 19, -10}, false};
    break;
  case RISCV::SHA256SUM0:
    s = {32, {2, 13, 22}, false};
    break;
  case RISCV::SHA256SUM1:
    s = {32, {6, 11, 25}, false};
    break;
  case RISCV::SHA512SIG0:
    s = {64, {1, 8, -7}, false};
    break;
  case RISCV::SHA512SIG1:
    s = {64, {19, 61, -6}, false};
    break;
  case RISCV::SHA512SUM0:
    s = {64, {28, 34, 39}, false};
    break;
  case RISCV::SHA512SUM1:
    s = {64, {14, 18, 41}, false};
    break;
  // rol32 by 9 and 17 is ror32 by 23 and 15
  case RISCV::SM3P0:
    s = {32, {23, 15, 0}, true};
    break;
  // rol32 by 15 and 23 is ror32 by 17 and 9
  case RISCV::SM3P1:
    s = {32, {17, 9, 0}, true};
    break;
  default:
    llvm_unreachable("not a sigma instruction");
  }
  Value *x = readFromRegOperand(1);
  if (s.w == 32)
    x = createTrunc(x, getIntTy(32));
  Value *res = s.keepInput ? x : nullptr;
  for (int r : s.r) {
    if (r == 0)
      continue;
    Value *t = r > 0 ? (Value *)createFShr(x, x, getUnsignedIntConst(r, s.w))
                     : createRawLShr(x, getUnsignedIntConst(-r, s.w));
    res = res ? createXor(res, t) : t;
  }
  updateOutputReg(res, /*SExt=*/true);
}

// SM4ED, SM4KS (Zksed): byte bs of rs2 through the SM4 S-box, then the
// linear transform L (SM4ED) or L' (SM4KS) on the zero-extended byte,
// rotated left by 8 * bs and XORed into the low word of rs1; the result is
// sign-extended
void riscv2llvm::liftSM4(unsigned opcode) {
  bool ks = opcode == RISCV::SM4KS;
  unsigned bs = getImm(3);
  auto i32 = getIntTy(32);
  auto rs1 = createTrunc(readFromRegOperand(1), i32);
  auto rs2 = createTrunc(readFromRegOperand(2), i32);
  auto byte = createTrunc(
      createRawLShr(rs2, getUnsignedIntConst(8 * bs, 32)), getIntTy(8));
  auto sb = createBitCast(
      sboxLookup(createBitCast(byte, getVecTy(8, 1)), CryptoSbox::SM4),
      getIntTy(8));
  Value *x = createZExt(sb, i32);
  auto c = [&](uint64_t v) { return getUnsignedIntConst(v, 32); };
  auto shl = [&](Value *v, unsigned k) { return createRawShl(v, c(k)); };
  Value *y;
  if (!ks) {
    y = createXor(x, shl(x, 8));
    y = createXor(y, shl(x, 2));
    y = createXor(y, shl(x, 18));
    y = createXor(y, shl(createAnd(x, c(0x3f)), 26));
    y = createXor(y, shl(createAnd(x, c(0xc0)), 10));
  } else {
    y = createXor(x, shl(createAnd(x, c(0x07)), 29));
    y = createXor(y, shl(createAnd(x, c(0xfe)), 7));
    y = createXor(y, shl(createAnd(x, c(0x01)), 23));
    y = createXor(y, shl(createAnd(x, c(0xf8)), 13));
  }
  Value *z = bs ? (Value *)createFShl(y, y, c(8 * bs)) : y;
  updateOutputReg(createXor(z, rs1), /*SExt=*/true);
}

/*
 * vector cryptography (Zvkned, Zvknha, Zvknhb, Zvkg, Zvksed, Zvksh). Each
 * instruction works on element groups of EGS elements of SEW bits; the
 * group's elements are its words from least to most significant. These are
 * unmasked, and the usual tail policy applies to the elements past vl.
 * vstart is taken to be zero, as everywhere else in the lifter
 */

namespace {

// the SM4 round constants, ck in the ISA manual
const uint32_t sm4CK[32] = {
    0x00070E15, 0x1C232A31, 0x383F464D, 0x545B6269, 0x70777E85, 0x8C939AA1,
    0xA8AFB6BD, 0xC4CBD2D9, 0xE0E7EEF5, 0xFC030A11, 0x181F262D, 0x343B4249,
    0x50575E65, 0x6C737A81, 0x888F969D, 0xA4ABB2B9, 0xC0C7CED5, 0xDCE3EAF1,
    0xF8FF060D, 0x141B2229, 0x30373E45, 0x4C535A61, 0x686F767D, 0x848B9299,
    0xA0A7AEB5, 0xBCC3CAD1, 0xD8DFE6ED, 0xF4FB0209, 0x10171E25, 0x2C333A41,
    0x484F565D, 0x646B7279};

// aes_decode_rcon
uint32_t aesRcon(unsigned r) {
  static const uint32_t rcon[10] = {0x01, 0x02, 0x04, 0x08, 0x10,
                                    0x20, 0x40, 0x80, 0x1b, 0x36};
  return r < 10 ? rcon[r] : 0;
}

} // namespace

// the checks every element-group instruction makes, and the element
// counts it works with. sews lists the SEWs it is defined for; EGW is the
// group width in bits, or 0 for 4 * SEW. vl has to be a multiple of EGS, or the instruction
// is reserved: vl is not always known statically, so this is asserted
riscv2llvm::VecCryptoCfg
riscv2llvm::vecCryptoSetup(std::initializer_list<unsigned> sews,
                           unsigned EGW, const char *name) {
  auto cfg = getVConfig();
  bool okSEW = false;
  for (auto s : sews)
    okSEW |= cfg.SEW == s;
  if (!okSEW)
    vectorError(string(name) + " is reserved for SEW " + to_string(cfg.SEW));
  // EGW = 0 means four elements: SHA-2's group is 128 or 256 bits
  if (EGW == 0)
    EGW = 4 * cfg.SEW;
  // LMUL * VLEN < EGW raises illegal-instruction, even when vl = 0
  if ((cfg.LMULLog2 >= 0 ? (uint64_t(VLEN) << cfg.LMULLog2)
                         : (uint64_t(VLEN) >> -cfg.LMULLog2)) < EGW)
    vectorError(string(name) + " needs LMUL * VLEN >= " + to_string(EGW));
  VecCryptoCfg c;
  c.cfg = cfg;
  c.EGS = EGW / cfg.SEW;
  c.n = numVElts(cfg.SEW, cfg.LMULLog2);
  c.groups = c.n / c.EGS;
  c.vl = readVL();
  assertTrue(createICmp(
      ICmpInst::ICMP_EQ,
      createURem(c.vl, getUnsignedIntConst(c.EGS, 64)),
      getUnsignedIntConst(0, 64)));
  return c;
}

// operand idx, a vector register group with the configured SEW and LMUL
Value *riscv2llvm::readVecCryptoGroup(const VecCryptoCfg &c, int idx) {
  return readVGroup(vregRange(CurInst->getOperand(idx).getReg()).first,
                    c.cfg.SEW, c.cfg.LMULLog2);
}

// operand idx holding a scalar element group (the .vs forms), repeated
// once for each element group of the destination
Value *riscv2llvm::readVecCryptoScalarEG(const VecCryptoCfg &c, int idx) {
  // with VLEN >= EGW the scalar group is the start of one register
  assert(VLEN >= c.EGS * c.cfg.SEW);
  auto reg = readVGroup(vregRange(CurInst->getOperand(idx).getReg()).first,
                        c.cfg.SEW, 0);
  SmallVector<int, 64> mask;
  for (unsigned i = 0; i < c.n; ++i)
    mask.push_back(i % c.EGS);
  return createShuffleVector(reg, mask);
}

// the register groups of operands a and b must not overlap
void riscv2llvm::checkVecCryptoOverlap(const VecCryptoCfg &c, int a, int b,
                                       unsigned bRegs, const char *name) {
  auto ra = vregRange(CurInst->getOperand(a).getReg()).first;
  auto rb = vregRange(CurInst->getOperand(b).getReg()).first;
  unsigned na = numVRegs(c.cfg.LMULLog2);
  if (ra < rb + bRegs && rb < ra + na)
    vectorError(string(name) + ": the destination overlaps a source in a "
                               "way that is reserved");
}

void riscv2llvm::writeVecCryptoResult(const VecCryptoCfg &c, Value *res) {
  writeVGroup(vregRange(CurInst->getOperand(0).getReg()).first, c.cfg.SEW,
              c.cfg.LMULLog2, res, c.vl, nullptr, c.cfg.tailAgnostic,
              c.cfg.maskAgnostic);
}

// VAESEF, VAESEM, VAESDF, VAESDM (.vv and .vs), VAESZ.VS (Zvkned): one
// AES round on each 128-bit group of vd, with the round key from the same
// group of vs2 (.vv) or from group 0 of vs2 (.vs). bytes 4c..4c+3 of a
// group are its column c, from least to most significant
void riscv2llvm::liftVAES(unsigned opcode) {
  bool vs = opcode == RISCV::VAESEF_VS || opcode == RISCV::VAESEM_VS ||
            opcode == RISCV::VAESDF_VS || opcode == RISCV::VAESDM_VS ||
            opcode == RISCV::VAESZ_VS;
  auto c = vecCryptoSetup({32}, 128, "vaes*");
  if (vs)
    checkVecCryptoOverlap(c, 0, 2, 1, "vaes*.vs");
  unsigned nb = c.n * 4;
  auto byteTy = getVecTy(8, nb);
  auto state = createBitCast(readVecCryptoGroup(c, 1), byteTy);
  auto key = createBitCast(
      vs ? readVecCryptoScalarEG(c, 2) : readVecCryptoGroup(c, 2), byteTy);
  // aes_shift_rows_fwd and _inv: byte r of output column c comes from
  // byte r of input column c + r (forward) or c - r (inverse), mod 4
  auto shiftRows = [&](Value *v, bool inv) {
    SmallVector<int, 64> mask;
    for (unsigned i = 0; i < nb; ++i) {
      unsigned g = i / 16, col = (i % 16) / 4, row = i % 4;
      unsigned src = inv ? (col + 4 - row) % 4 : (col + row) % 4;
      mask.push_back(g * 16 + src * 4 + row);
    }
    return createShuffleVector(v, mask);
  };
  Value *res;
  switch (opcode) {
  case RISCV::VAESEF_VV:
  case RISCV::VAESEF_VS:
    res = shiftRows(sboxLookup(state, CryptoSbox::AESFwd), false);
    res = createXor(res, key);
    break;
  case RISCV::VAESEM_VV:
  case RISCV::VAESEM_VS:
    res = shiftRows(sboxLookup(state, CryptoSbox::AESFwd), false);
    res = createXor(aesMixColumns(res, /*inverse=*/false), key);
    break;
  case RISCV::VAESDF_VV:
  case RISCV::VAESDF_VS:
    res = sboxLookup(shiftRows(state, true), CryptoSbox::AESInv);
    res = createXor(res, key);
    break;
  case RISCV::VAESDM_VV:
  case RISCV::VAESDM_VS:
    res = sboxLookup(shiftRows(state, true), CryptoSbox::AESInv);
    res = aesMixColumns(createXor(res, key), /*inverse=*/true);
    break;
  case RISCV::VAESZ_VS:
    res = createXor(state, key);
    break;
  default:
    llvm_unreachable("not a vector AES round");
  }
  writeVecCryptoResult(c, createBitCast(res, getVecTy(32, c.n)));
}

// SubWord on one i32
Value *riscv2llvm::aesSubWord(Value *w) {
  return createBitCast(
      sboxLookup(createBitCast(w, getVecTy(8, 4)), CryptoSbox::AESFwd),
      getIntTy(32));
}

// VAESKF1.VI vd, vs2, rnd and VAESKF2.VI vd, vs2, rnd (Zvkned): the next
// round key of the AES-128 and AES-256 key schedules. out-of-range round
// numbers are projected into range by flipping rnd[3], as the Sail code does
void riscv2llvm::liftVAESKF(unsigned opcode) {
  bool kf2 = opcode == RISCV::VAESKF2_VI;
  auto c = vecCryptoSetup({32}, 128, kf2 ? "vaeskf2" : "vaeskf1");
  unsigned rnd = getImm(kf2 ? 3 : 2) & 15;
  if (!kf2 && (rnd > 10 || rnd == 0))
    rnd ^= 8;
  if (kf2 && (rnd < 2 || rnd > 14))
    rnd ^= 8;
  auto cur = readVecCryptoGroup(c, kf2 ? 2 : 1);
  Value *prev = kf2 ? readVecCryptoGroup(c, 1) : nullptr;
  auto i32 = getIntTy(32);
  Value *res = getUndefVec(c.n, 32);
  for (unsigned g = 0; g < c.groups; ++g) {
    Value *k[4], *b[4];
    for (unsigned j = 0; j < 4; ++j) {
      k[j] = createExtractElement(cur, g * 4 + j);
      b[j] = kf2 ? createExtractElement(prev, g * 4 + j) : k[j];
    }
    Value *w0;
    if (kf2 && (rnd & 1)) {
      w0 = createXor(aesSubWord(k[3]), b[0]);
    } else {
      // aes_rotword is a rotate right by 8
      auto rot = createFShr(k[3], k[3], getUnsignedIntConst(8, 32));
      unsigned r = kf2 ? ((rnd >> 1) - 1) & 15 : (rnd - 1) & 15;
      w0 = createXor(createXor(aesSubWord(rot), ConstantInt::get(i32, aesRcon(r))),
                     b[0]);
    }
    Value *w = w0;
    res = createInsertElement(res, w, g * 4);
    for (unsigned j = 1; j < 4; ++j) {
      w = createXor(w, b[j]);
      res = createInsertElement(res, w, g * 4 + j);
    }
  }
  writeVecCryptoResult(c, res);
}

// VGHSH.VV vd, vs2, vs1 and VGMUL.VV vd, vs2 (Zvkg): multiplication in
// GF(2^128) as GCM defines it, on operands whose bits are reversed within
// each byte. this is the Sail code's bit-serial loop, unrolled
void riscv2llvm::liftVGCM(unsigned opcode) {
  bool ghsh = opcode == RISCV::VGHSH_VV;
  auto c = vecCryptoSetup({32}, 128, ghsh ? "vghsh" : "vgmul");
  auto i128 = getIntTy(128);
  auto groupTy = getVecTy(128, c.groups);
  auto y = createBitCast(readVecCryptoGroup(c, 1), groupTy);
  auto h = createBitCast(readVecCryptoGroup(c, 2), groupTy);
  Value *x = ghsh ? createBitCast(readVecCryptoGroup(c, 3), groupTy) : nullptr;
  auto brev8 = [&](Value *v) { return createBSwap(createBitReverse(v)); };
  auto one = ConstantInt::get(i128, 1);
  auto poly = ConstantInt::get(i128, 0x87);
  auto zero = ConstantInt::get(i128, 0);
  Value *res = UndefValue::get(groupTy);
  for (unsigned g = 0; g < c.groups; ++g) {
    Value *Y = createExtractElement(y, g);
    Value *H = brev8(createExtractElement(h, g));
    Value *S = ghsh ? brev8(createXor(Y, createExtractElement(x, g)))
                    : brev8(Y);
    Value *Z = zero;
    for (unsigned bit = 0; bit < 128; ++bit) {
      auto sBit = createTrunc(
          createRawLShr(S, ConstantInt::get(i128, bit)), getIntTy(1));
      Z = createXor(Z, createSelect(sBit, H, zero));
      auto reduce = createICmp(ICmpInst::ICMP_SLT, H, zero);
      auto shifted = createRawShl(H, one);
      H = createSelect(reduce, createXor(shifted, poly), shifted);
    }
    res = createInsertElement(res, brev8(Z), g);
  }
  writeVecCryptoResult(c, createBitCast(res, getVecTy(32, c.n)));
}

// sum0, sum1, sig0, sig1 for SHA-256 (SEW = 32) or SHA-512 (SEW = 64)
Value *riscv2llvm::shaFn(Value *x, unsigned SEW, unsigned which) {
  // rotate amounts, with a negative one meaning a plain right shift
  static const int r32[4][3] = {
      {2, 13, 22}, {6, 11, 25}, {7, 18, -3}, {17, 19, -10}};
  static const int r64[4][3] = {
      {28, 34, 39}, {14, 18, 41}, {1, 8, -7}, {19, 61, -6}};
  const int *r = SEW == 32 ? r32[which] : r64[which];
  Value *res = nullptr;
  for (unsigned i = 0; i < 3; ++i) {
    Value *t = r[i] > 0
                   ? (Value *)createFShr(x, x, getUnsignedIntConst(r[i], SEW))
                   : createRawLShr(x, getUnsignedIntConst(-r[i], SEW));
    res = res ? createXor(res, t) : t;
  }
  return res;
}

// VSHA2CH.VV, VSHA2CL.VV vd, vs2, vs1 (Zvknha, Zvknhb): two rounds of the
// SHA-2 compression function. vs2 holds {a, b, e, f} and vd {c, d, g, h}
// (most significant word first); the message words plus constants are
// words 2-3 of vs1 (ch) or words 0-1 (cl). the result is {a, b, e, f}.
// VSHA2MS.VV vd, vs2, vs1: four words of the message schedule
void riscv2llvm::liftVSHA2(unsigned opcode) {
  auto c = vecCryptoSetup({32, 64}, 0, "vsha2*");
  unsigned S = c.cfg.SEW;
  unsigned nr = numVRegs(c.cfg.LMULLog2);
  checkVecCryptoOverlap(c, 0, 2, nr, "vsha2*");
  checkVecCryptoOverlap(c, 0, 3, nr, "vsha2*");
  auto vd = readVecCryptoGroup(c, 1);
  auto vs2 = readVecCryptoGroup(c, 2);
  auto vs1 = readVecCryptoGroup(c, 3);
  Value *res = getUndefVec(c.n, S);
  auto el = [&](Value *v, unsigned g, unsigned k) {
    return createExtractElement(v, g * 4 + k);
  };
  for (unsigned g = 0; g < c.groups; ++g) {
    Value *out[4];
    if (opcode == RISCV::VSHA2MS_VV) {
      Value *W[20];
      for (unsigned k = 0; k < 4; ++k)
        W[k] = el(vd, g, k);
      W[4] = el(vs2, g, 0);
      W[9] = el(vs2, g, 1);
      W[10] = el(vs2, g, 2);
      W[11] = el(vs2, g, 3);
      for (unsigned k = 0; k < 4; ++k)
        W[12 + k] = el(vs1, g, k);
      for (unsigned t = 16; t < 20; ++t)
        W[t] = createAdd(createAdd(shaFn(W[t - 2], S, 3), W[t - 7]),
                         createAdd(shaFn(W[t - 15], S, 2), W[t - 16]));
      for (unsigned k = 0; k < 4; ++k)
        out[k] = W[16 + k];
    } else {
      Value *a = el(vs2, g, 3), *b = el(vs2, g, 2), *e = el(vs2, g, 1),
            *f = el(vs2, g, 0);
      Value *cc = el(vd, g, 3), *d = el(vd, g, 2), *gg = el(vd, g, 1),
            *h = el(vd, g, 0);
      unsigned w0 = opcode == RISCV::VSHA2CL_VV ? 0 : 2;
      Value *W[2] = {el(vs1, g, w0), el(vs1, g, w0 + 1)};
      for (unsigned round = 0; round < 2; ++round) {
        auto ch = createXor(createAnd(e, f), createAnd(createNot(e), gg));
        auto maj = createXor(createXor(createAnd(a, b), createAnd(a, cc)),
                             createAnd(b, cc));
        auto T1 = createAdd(createAdd(createAdd(h, shaFn(e, S, 1)), ch),
                            W[round]);
        auto T2 = createAdd(shaFn(a, S, 0), maj);
        h = gg;
        gg = f;
        f = e;
        e = createAdd(d, T1);
        d = cc;
        cc = b;
        b = a;
        a = createAdd(T1, T2);
      }
      out[3] = a, out[2] = b, out[1] = e, out[0] = f;
    }
    for (unsigned k = 0; k < 4; ++k)
      res = createInsertElement(res, out[k], g * 4 + k);
  }
  writeVecCryptoResult(c, res);
}

Value *riscv2llvm::rol32(Value *x, unsigned n) {
  n %= 32;
  return n ? (Value *)createFShl(x, x, getUnsignedIntConst(n, 32)) : x;
}

// VSM4K.VI vd, vs2, uimm (Zvksed): four rounds of the SM4 key schedule,
// using round constants 4 * uimm[2:0] onward.
// VSM4R.VV, VSM4R.VS vd, vs2: four SM4 rounds on each group of vd, with
// round keys from the same group of vs2 (.vv) or group 0 (.vs)
void riscv2llvm::liftVSM4(unsigned opcode) {
  bool kSched = opcode == RISCV::VSM4K_VI;
  auto c = vecCryptoSetup({32}, 128, kSched ? "vsm4k" : "vsm4r");
  bool vs = opcode == RISCV::VSM4R_VS;
  if (vs)
    checkVecCryptoOverlap(c, 0, 2, 1, "vsm4r.vs");
  auto subword = [&](Value *w) {
    return createBitCast(
        sboxLookup(createBitCast(w, getVecTy(8, 4)), CryptoSbox::SM4),
        getIntTy(32));
  };
  Value *res = getUndefVec(c.n, 32);
  if (kSched) {
    unsigned rnd = getImm(2) & 7;
    auto keys = readVecCryptoGroup(c, 1);
    for (unsigned g = 0; g < c.groups; ++g) {
      Value *rk[8];
      for (unsigned k = 0; k < 4; ++k)
        rk[k] = createExtractElement(keys, g * 4 + k);
      for (unsigned k = 0; k < 4; ++k) {
        auto B = createXor(
            createXor(createXor(rk[k + 1], rk[k + 2]), rk[k + 3]),
            getUnsignedIntConst(sm4CK[4 * rnd + k], 32));
        auto S = subword(B);
        // ROUND_KEY(X, S) = X ^ S ^ rol32(S, 13) ^ rol32(S, 23)
        rk[k + 4] = createXor(
            rk[k], createXor(createXor(S, rol32(S, 13)), rol32(S, 23)));
        res = createInsertElement(res, rk[k + 4], g * 4 + k);
      }
    }
  } else {
    auto data = readVecCryptoGroup(c, 1);
    auto keys = vs ? readVecCryptoScalarEG(c, 2) : readVecCryptoGroup(c, 2);
    for (unsigned g = 0; g < c.groups; ++g) {
      Value *x[8];
      for (unsigned k = 0; k < 4; ++k)
        x[k] = createExtractElement(data, g * 4 + k);
      for (unsigned k = 0; k < 4; ++k) {
        auto B = createXor(createXor(createXor(x[k + 1], x[k + 2]), x[k + 3]),
                           createExtractElement(keys, g * 4 + k));
        auto S = subword(B);
        // sm4_round(X, S) = X ^ S ^ rol32(S, 2) ^ rol32(S, 10) ^
        //                   rol32(S, 18) ^ rol32(S, 24)
        auto L = createXor(createXor(createXor(S, rol32(S, 2)), rol32(S, 10)),
                           createXor(rol32(S, 18), rol32(S, 24)));
        x[k + 4] = createXor(x[k], L);
        res = createInsertElement(res, x[k + 4], g * 4 + k);
      }
    }
  }
  writeVecCryptoResult(c, res);
}

// VSM3ME.VV vd, vs2, vs1 (Zvksh): eight words of the SM3 message
// expansion, from w[0..7] in vs1 and w[8..15] in vs2. SM3 words are big
// endian, so each is byte-swapped on the way in and out.
// VSM3C.VI vd, vs2, uimm: two rounds of the SM3 compression function,
// rounds 2 * uimm and 2 * uimm + 1
void riscv2llvm::liftVSM3(unsigned opcode) {
  bool me = opcode == RISCV::VSM3ME_VV;
  auto c = vecCryptoSetup({32}, 256, me ? "vsm3me" : "vsm3c");
  checkVecCryptoOverlap(c, 0, me ? 1 : 2, numVRegs(c.cfg.LMULLog2),
                        me ? "vsm3me" : "vsm3c");
  auto el = [&](Value *v, unsigned g, unsigned k) {
    return createBSwap(createExtractElement(v, g * 8 + k));
  };
  auto P0 = [&](Value *x) {
    return createXor(createXor(x, rol32(x, 9)), rol32(x, 17));
  };
  auto P1 = [&](Value *x) {
    return createXor(createXor(x, rol32(x, 15)), rol32(x, 23));
  };
  Value *res = getUndefVec(c.n, 32);
  if (me) {
    auto vs2 = readVecCryptoGroup(c, 1);
    auto vs1 = readVecCryptoGroup(c, 2);
    for (unsigned g = 0; g < c.groups; ++g) {
      Value *w[24];
      for (unsigned k = 0; k < 8; ++k) {
        w[k] = el(vs1, g, k);
        w[8 + k] = el(vs2, g, k);
      }
      // ZVKSH_W(M16, M9, M3, M13, M6) =
      //   P1(M16 ^ M9 ^ rol32(M3, 15)) ^ rol32(M13, 7) ^ M6
      for (unsigned t = 16; t < 24; ++t) {
        auto in = createXor(createXor(w[t - 16], w[t - 9]),
                            rol32(w[t - 3], 15));
        w[t] = createXor(createXor(P1(in), rol32(w[t - 13], 7)), w[t - 6]);
        res = createInsertElement(res, createBSwap(w[t]), g * 8 + (t - 16));
      }
    }
  } else {
    unsigned rnds = getImm(3) & 31;
    auto vd = readVecCryptoGroup(c, 1);
    auto vs2 = readVecCryptoGroup(c, 2);
    for (unsigned g = 0; g < c.groups; ++g) {
      // {H, G, F, E, D, C, B, A}, most significant first
      Value *A = el(vd, g, 0), *B = el(vd, g, 1), *C = el(vd, g, 2),
            *D = el(vd, g, 3), *E = el(vd, g, 4), *F = el(vd, g, 5),
            *G = el(vd, g, 6), *H = el(vd, g, 7);
      Value *w[2] = {el(vs2, g, 0), el(vs2, g, 1)};
      Value *x[2] = {createXor(w[0], el(vs2, g, 4)),
                     createXor(w[1], el(vs2, g, 5))};
      Value *outA[2], *outC[2], *outE[2], *outG[2];
      for (unsigned r = 0; r < 2; ++r) {
        unsigned j = 2 * rnds + r;
        uint32_t T = j <= 15 ? 0x79CC4519 : 0x7A879D8A;
        auto Tj = getUnsignedIntConst(
            j % 32 ? ((T << (j % 32)) | (T >> (32 - j % 32))) : T, 32);
        auto a12 = rol32(A, 12);
        auto ss1 = rol32(createAdd(createAdd(a12, E), Tj), 7);
        auto ss2 = createXor(ss1, a12);
        Value *ff, *gg;
        if (j <= 15) {
          ff = createXor(createXor(A, B), C);
          gg = createXor(createXor(E, F), G);
        } else {
          ff = createOr(createOr(createAnd(A, B), createAnd(A, C)),
                        createAnd(B, C));
          gg = createOr(createAnd(E, F), createAnd(createNot(E), G));
        }
        auto tt1 = createAdd(createAdd(createAdd(ff, D), ss2), x[r]);
        auto tt2 = createAdd(createAdd(createAdd(gg, H), ss1), w[r]);
        D = C;
        C = rol32(B, 9);
        B = A;
        A = tt1;
        H = G;
        G = rol32(F, 19);
        F = E;
        E = P0(tt2);
        outA[r] = A, outC[r] = C, outE[r] = E, outG[r] = G;
      }
      // {G1, G2, E1, E2, C1, C2, A1, A2}, most significant first
      Value *out[8] = {outA[1], outA[0], outC[1], outC[0],
                       outE[1], outE[0], outG[1], outG[0]};
      for (unsigned k = 0; k < 8; ++k)
        res = createInsertElement(res, createBSwap(out[k]), g * 8 + k);
    }
  }
  writeVecCryptoResult(c, res);
}

/*
    ARM v8 Hardware Accelerated Code for CRC32 CRC32C and AES Processing in mORMot 2.
    Since the FPC AARCH64 inlined asm is very limited, we used C code and static linking.
    
*/

#include <stdint.h>
#include <arm_neon.h>

#include <arm_acle.h>

// Fixed-size copies compile into unaligned loads/stores on AArch64.
// Do not dereference a wider integer pointer into a caller's byte buffer.
static inline uint16_t load16(const void *p)
{
  uint16_t v;
  __builtin_memcpy(&v, p, sizeof(v));
  return v;
}

static inline uint32_t load32(const void *p)
{
  uint32_t v;
  __builtin_memcpy(&v, p, sizeof(v));
  return v;
}

static inline uint64_t load64(const void *p)
{
  uint64_t v;
  __builtin_memcpy(&v, p, sizeof(v));
  return v;
}

static inline void store32(void *p, uint32_t v)
{
  __builtin_memcpy(p, &v, sizeof(v));
}

#define CRC32X(crc, value)  ((crc) = __crc32d((crc), (value)))
#define CRC32W(crc, value)  ((crc) = __crc32w((crc), (value)))
#define CRC32H(crc, value)  ((crc) = __crc32h((crc), (value)))
#define CRC32B(crc, value)  ((crc) = __crc32b((crc), (value)))
#define CRC32CX(crc, value) ((crc) = __crc32cd((crc), (value)))
#define CRC32CW(crc, value) ((crc) = __crc32cw((crc), (value)))
#define CRC32CH(crc, value) ((crc) = __crc32ch((crc), (value)))
#define CRC32CB(crc, value) ((crc) = __crc32cb((crc), (value)))

uint32_t crc32arm64(uint32_t crc, const uint8_t *p, unsigned int len)
{
	int64_t length = len;
  if (!p)
    return crc;
  crc = ~crc;
  
  if (length >= 32)
  {
    // align reads to 8 bytes
    if ((uintptr_t)p & sizeof(uint8_t))
    {
      CRC32B(crc, *p);
      p++;
      length--;
    }
    if ((uintptr_t)p & sizeof(uint16_t)) {
      CRC32H(crc, load16(p));
      p += sizeof(uint16_t);
      length -= sizeof(uint16_t);
    }
    if ((uintptr_t)p & sizeof(uint32_t)) {
      CRC32W(crc, load32(p));
      p += sizeof(uint32_t);
      length -= sizeof(uint32_t);
    }
    // handle 32 bytes per loop
    while ((length -= 32) >= 0) {
      CRC32X(crc, load64(p));
      p += sizeof(uint64_t);
      CRC32X(crc, load64(p));
      p += sizeof(uint64_t);
      CRC32X(crc, load64(p));
      p += sizeof(uint64_t);
      CRC32X(crc, load64(p));
      p += sizeof(uint64_t);
    }
  }
  // remaining 0..31 bytes
	if (length & 16) {
		CRC32X(crc, load64(p));
		p += sizeof(uint64_t);
		CRC32X(crc, load64(p));
		p += sizeof(uint64_t);
	}
	if (length & sizeof(uint64_t)) {
		CRC32X(crc, load64(p));
		p += sizeof(uint64_t);
	}
	if (length & sizeof(uint32_t)) {
		CRC32W(crc, load32(p));
		p += sizeof(uint32_t);
	}
	if (length & sizeof(uint16_t)) {
		CRC32H(crc, load16(p));
		p += sizeof(uint16_t);
	}
	if (length & sizeof(uint8_t))
		CRC32B(crc, *p);

	return ~crc;
}

uint32_t crc32carm64(uint32_t crc, const uint8_t *p, unsigned int len)
{
	int64_t length = len;
  if (!p)
    return crc;
  crc = ~crc;

  if (length >= 32)
  {
    // align reads to 8 bytes
    if ((uintptr_t)p & sizeof(uint8_t))
    {
      CRC32CB(crc, *p);
      p++;
      length--;
    }
    if ((uintptr_t)p & sizeof(uint16_t)) {
      CRC32CH(crc, load16(p));
      p += sizeof(uint16_t);
      length -= sizeof(uint16_t);
    }
    if ((uintptr_t)p & sizeof(uint32_t)) {
      CRC32CW(crc, load32(p));
      p += sizeof(uint32_t);
      length -= sizeof(uint32_t);
    }
    // handle 32 bytes per loop
    while ((length -= 32) >= 0) {
      CRC32CX(crc, load64(p));
      p += sizeof(uint64_t);
      CRC32CX(crc, load64(p));
      p += sizeof(uint64_t);
      CRC32CX(crc, load64(p));
      p += sizeof(uint64_t);
      CRC32CX(crc, load64(p));
      p += sizeof(uint64_t);
    }
  }
  // remaining 0..31 bytes
	if (length & 16) {
		CRC32CX(crc, load64(p));
		p += sizeof(uint64_t);
		CRC32CX(crc, load64(p));
		p += sizeof(uint64_t);
	}
	if (length & sizeof(uint64_t)) {
		CRC32CX(crc, load64(p));
		p += sizeof(uint64_t);
	}
	if (length & sizeof(uint32_t)) {
		CRC32CW(crc, load32(p));
		p += sizeof(uint32_t);
	}
	if (length & sizeof(uint16_t)) {
		CRC32CH(crc, load16(p));
		p += sizeof(uint16_t);
	}
	if (length & sizeof(uint8_t))
		CRC32CB(crc, *p);

	return ~crc;
}

uint32_t crc32cby4arm64(uint32_t crc, uint32_t value)
{
		CRC32CW(crc, value);
    return crc;
}

void crc32blockarm64(uint32_t *crc128, uint32_t *data128)
{
  unsigned char *c = (unsigned char *)crc128;
  const unsigned char *d = (const unsigned char *)data128;
  uint32_t crc0 = load32(c),     crc1 = load32(c + 4);
  uint32_t crc2 = load32(c + 8), crc3 = load32(c + 12);
  CRC32CW(crc0, load32(d));
  CRC32CW(crc1, load32(d + 4));
  CRC32CW(crc2, load32(d + 8));
  CRC32CW(crc3, load32(d + 12));
  store32(c, crc0);
  store32(c + 4, crc1);
  store32(c + 8, crc2);
  store32(c + 12, crc3);
}

void crc32blocksarm64(uint32_t *crc128, uint32_t *data128, int count)
{
  unsigned char *c = (unsigned char *)crc128;
  const unsigned char *d = (const unsigned char *)data128;
  uint32_t crc0, crc1, crc2, crc3;
  if (count <= 0)
    return;
  crc0 = load32(c);     crc1 = load32(c + 4);
  crc2 = load32(c + 8); crc3 = load32(c + 12);
  do
  {
    CRC32CW(crc0, load32(d));
    CRC32CW(crc1, load32(d + 4));
    CRC32CW(crc2, load32(d + 8));
    CRC32CW(crc3, load32(d + 12));
    d += 16;
  } while (--count > 0);
  store32(c, crc0);
  store32(c + 4, crc1);
  store32(c + 8, crc2);
  store32(c + 12, crc3);
}

static inline uint8x16_t aesencryptblock(const uint8_t* keys, uint32_t rounds,
                                       uint8x16_t block)
{
  while (rounds > 1) // will be properly inlined in 128/192/256 functions below
  {
    block = vaesmcq_u8(vaeseq_u8(block, vld1q_u8(keys)));
    keys += 16;
    rounds--;
  }
  return veorq_u8(vaeseq_u8(block, vld1q_u8(keys)), vld1q_u8(keys+16));
}

static void aesencrypt(uint8_t* keys, uint32_t rounds,
                     const uint8_t* inBlock, uint8_t* outBlock)
{
  vst1q_u8(outBlock, aesencryptblock(keys, rounds, vld1q_u8(inBlock)));
}

void aesencryptarm128(uint8_t* keys, const uint8_t* inBlock, uint8_t* outBlock)
{
  aesencrypt(keys, 10, inBlock, outBlock);
}

void aesencryptarm192(uint8_t* keys, const uint8_t* inBlock, uint8_t* outBlock)
{
  aesencrypt(keys, 12, inBlock, outBlock);
}

void aesencryptarm256(uint8_t* keys, const uint8_t* inBlock, uint8_t* outBlock)
{
  aesencrypt(keys, 14, inBlock, outBlock);
}

// Four independent AES states. Keep vector aggregates private to this C file;
// exported entry points only take pointers and fixed-width integer arguments.
typedef struct {
  uint8x16_t b0, b1, b2, b3;
} aesblocks4;

static inline aesblocks4 load4(const uint8_t* src)
{
  aesblocks4 b;
  b.b0 = vld1q_u8(src);
  b.b1 = vld1q_u8(src + 16);
  b.b2 = vld1q_u8(src + 32);
  b.b3 = vld1q_u8(src + 48);
  return b;
}

static inline void store4(uint8_t* dst, aesblocks4 b)
{
  vst1q_u8(dst,      b.b0);
  vst1q_u8(dst + 16, b.b1);
  vst1q_u8(dst + 32, b.b2);
  vst1q_u8(dst + 48, b.b3);
}

static inline aesblocks4 xor4(aesblocks4 a, aesblocks4 b)
{
  a.b0 = veorq_u8(a.b0, b.b0);
  a.b1 = veorq_u8(a.b1, b.b1);
  a.b2 = veorq_u8(a.b2, b.b2);
  a.b3 = veorq_u8(a.b3, b.b3);
  return a;
}

// mORMot ARM64 targets are little-endian. Keep the 96-bit nonce unchanged.
static inline uint8x16_t aesctr32block(uint32x4_t iv, uint32_t ctr)
{
  return vreinterpretq_u8_u32(vsetq_lane_u32(__builtin_bswap32(ctr), iv, 3));
}

// Four counter blocks and one AES round, shared by CTR and pipelined GCM.
static inline aesblocks4 aesctr4_start(uint32x4_t iv, uint32_t ctr)
{
  aesblocks4 b;
  b.b0 = aesctr32block(iv, ctr);
  b.b1 = aesctr32block(iv, ctr + 1);
  b.b2 = aesctr32block(iv, ctr + 2);
  b.b3 = aesctr32block(iv, ctr + 3);
  return b;
}

static inline void aes_round4(aesblocks4* b, uint8x16_t k)
{
  // Adjacent AESE/AESMC pairs may be fused on some ARM implementations.
  b->b0 = vaesmcq_u8(vaeseq_u8(b->b0, k));
  b->b1 = vaesmcq_u8(vaeseq_u8(b->b1, k));
  b->b2 = vaesmcq_u8(vaeseq_u8(b->b2, k));
  b->b3 = vaesmcq_u8(vaeseq_u8(b->b3, k));
}

// Finish an AES encryption starting at any full round; rounds >= 1.
static inline aesblocks4 aesctr4_finish(const uint8_t* keys, uint32_t rounds,
                                       aesblocks4 b)
{
  uint8x16_t k;
  while (rounds > 1)
  {
    aes_round4(&b, vld1q_u8(keys));
    keys += 16;
    rounds--;
  }
  k = vld1q_u8(keys);
  b.b0 = vaeseq_u8(b.b0, k);
  b.b1 = vaeseq_u8(b.b1, k);
  b.b2 = vaeseq_u8(b.b2, k);
  b.b3 = vaeseq_u8(b.b3, k);
  k = vld1q_u8(keys + 16);
  b.b0 = veorq_u8(b.b0, k);
  b.b1 = veorq_u8(b.b1, k);
  b.b2 = veorq_u8(b.b2, k);
  b.b3 = veorq_u8(b.b3, k);
  return b;
}

// AES-CTR over the low 32 bits of a big-endian counter, like AES-NI.
static inline aesblocks4 aesctr4(const uint8_t* keys, uint32_t rounds,
                                uint32x4_t iv, uint32_t ctr)
{
  return aesctr4_finish(keys, rounds, aesctr4_start(iv, ctr));
}

// Encrypt/decrypt full blocks using the encryption schedule (rounds=10/12/14).
// Like GCM inc32(), only the last 32 bits wrap; the first 12 bytes never change.
// The input IV is not modified: Pascal owns counter advancement and NIST carry.
// src/dst may be unaligned and identical, but not partially overlapping.
// keys and iv must not overlap the destination. A zero count is a no-op.
void aesctrarm32(const uint8_t* src, uint8_t* dst, uintptr_t blocks,
                 const uint8_t* keys, const uint8_t* iv, uint32_t rounds)
{
  uint32x4_t prefix;
  uint32_t ctr;
  if (!blocks)
    return;
  prefix = vreinterpretq_u32_u8(vld1q_u8(iv));
  ctr = __builtin_bswap32(load32(iv + 12));
  while (blocks >= 4)
  {
    aesblocks4 b = aesctr4(keys, rounds, prefix, ctr);
    store4(dst, xor4(b, load4(src)));
    ctr += 4;
    src += 64;
    dst += 64;
    blocks -= 4;
  }
  while (blocks)
  {
    uint8x16_t b = aesencryptblock(keys, rounds, aesctr32block(prefix, ctr++));
    vst1q_u8(dst, veorq_u8(b, vld1q_u8(src)));
    src += 16;
    dst += 16;
    blocks--;
  }
}

// this function doesn't give the proper results -> use plain MakeDecrKeyPas
void MakeDecrKeyArm(uint32_t rounds, uint8_t* keys)
{
  uint8x16_t block;
    
  while (rounds > 0)
  {
    keys += 16;
    vst1q_u8(keys, vaesimcq_u8(vld1q_u8(keys)));
    rounds--;
  }
}

static void aesdecrypt(uint8_t* keys, uint32_t rounds,
                     const uint8_t* inBlock, uint8_t* outBlock)
{
  uint8x16_t block = vld1q_u8(inBlock);
  keys += 16 * rounds;

  while (rounds > 1) // will be properly inlined in 128/192/256 functions below
  {
    block = vaesimcq_u8(vaesdq_u8(block, vld1q_u8(keys)));
    keys -= 16;
    rounds--;
  }
  vst1q_u8(outBlock, veorq_u8(vaesdq_u8(block, vld1q_u8(keys)), vld1q_u8(keys-16)));
}

void aesdecryptarm128(uint8_t* keys, const uint8_t* inBlock, uint8_t* outBlock)
{
  aesdecrypt(keys, 10, inBlock, outBlock);
}

void aesdecryptarm192(uint8_t* keys, const uint8_t* inBlock, uint8_t* outBlock)
{
  aesdecrypt(keys, 12, inBlock, outBlock);
}

void aesdecryptarm256(uint8_t* keys, const uint8_t* inBlock, uint8_t* outBlock)
{
  aesdecrypt(keys, 14, inBlock, outBlock);
}

// ACLE vmull_p64 accepts scalar polynomial lanes; vmull_high_p64
// accepts vectors and selects their high lanes. Let the compiler allocate
// registers (in particular the ARM64EC restricted register set).
static inline poly128_t vmull_low_p64(poly64x2_t a, poly64x2_t b)
{
  return vmull_p64(vgetq_lane_p64(a, 0), vgetq_lane_p64(b, 0));
}

// Keep the pre-existing little-little-endian GHASH representation: RBIT in
// each byte maps GCM's bit ordering to the PMULL polynomial ordering. Split
// multiplication and reduction so multiple unreduced products can be XORed.
// Accumulate the three Karatsuba products separately: the middle cross
// term can be reconstructed just once before the common reduction.
// As in the original implementation, see [GCM-WP] algorithms 3 and 5.
typedef struct {
  uint8x16_t lo, mid, hi;
} gf128prod;

// Both 64-bit lanes contain the XOR of the low and high halves.
static inline uint8x16_t gf_xor_halves(uint8x16_t a)
{
  return veorq_u8(a, vextq_u8(a, a, 8));
}

// bx contains the precomputed XOR of b's halves in the selected lane.
// The constant high parameter lets the compiler choose PMULL or PMULL2
// without extracting the upper lane into a separate register.
static inline gf128prod gf_product(uint8x16_t a, uint8x16_t b,
                                  uint8x16_t bx, int high)
{
  gf128prod p;
  uint8x16_t ax = gf_xor_halves(a);
  p.lo = (uint8x16_t)vmull_low_p64((poly64x2_t)a, (poly64x2_t)b);
  p.hi = (uint8x16_t)vmull_high_p64((poly64x2_t)a, (poly64x2_t)b);
  p.mid = high ?
    (uint8x16_t)vmull_high_p64((poly64x2_t)ax, (poly64x2_t)bx) :
    (uint8x16_t)vmull_low_p64((poly64x2_t)ax, (poly64x2_t)bx);
  return p;
}

static inline void gf_accumulate(gf128prod* acc, uint8x16_t a, uint8x16_t b,
                                 uint8x16_t bx, int high)
{
  gf128prod p = gf_product(a, b, bx, high);
  acc->lo = veorq_u8(acc->lo, p.lo);
  acc->mid = veorq_u8(acc->mid, p.mid);
  acc->hi = veorq_u8(acc->hi, p.hi);
}

static inline uint8x16_t gf_reduce(gf128prod p)
{
  // Merge the middle word, then reduce modulo x^128 + x^7 + x^2 + x + 1.
  // Same two-PMULL reduction as the original gf_mul_h_arm().
  uint8x16_t z = vdupq_n_u8(0);
  uint8x16_t poly = (uint8x16_t)vdupq_n_u64(0x87);
  uint8x16_t lo = veorq_u8(p.lo, vextq_u8(z, p.mid, 8));
  uint8x16_t hi = veorq_u8(p.hi, vextq_u8(p.mid, z, 8));
  uint8x16_t t = (uint8x16_t)vmull_high_p64((poly64x2_t)hi, (poly64x2_t)poly);
  hi = veorq_u8(hi, vextq_u8(t, z, 8));
  lo = veorq_u8(lo, vextq_u8(z, t, 8));
  t = (uint8x16_t)vmull_low_p64((poly64x2_t)hi, (poly64x2_t)poly);
  return veorq_u8(lo, t);
}

// Karatsuba: (a.lo xor a.hi)*(b.lo xor b.hi) xor lo xor hi.
// XORing the three product sums first preserves this identity.
static inline uint8x16_t gf_reduce_karatsuba(gf128prod p)
{
  p.mid = veorq_u8(p.mid, veorq_u8(p.lo, p.hi));
  return gf_reduce(p);
}

static inline uint8x16_t gf_mul_reflected(uint8x16_t a, uint8x16_t b)
{
  return gf_reduce_karatsuba(gf_product(a, b, gf_xor_halves(b), 0));
}

static inline uint8x16_t gf_square_reflected(uint8x16_t a)
{
  // In characteristic two, the cross products cancel when squaring.
  gf128prod p;
  p.lo = (uint8x16_t)vmull_low_p64((poly64x2_t)a, (poly64x2_t)a);
  p.hi = (uint8x16_t)vmull_high_p64((poly64x2_t)a, (poly64x2_t)a);
  p.mid = vdupq_n_u8(0);
  return gf_reduce(p);
}

// GCM multiplication: a = a times b in GF(2^128), external GCM byte order.
void gf_mul_h_arm(unsigned char* a, const unsigned char* b)
{
  uint8x16_t x = vrbitq_u8(vld1q_u8(a));
  uint8x16_t h = vrbitq_u8(vld1q_u8(b));
  vst1q_u8(a, vrbitq_u8(gf_mul_reflected(x, h)));
}

// First 96 bytes of gf_t4k: reflected H, H^2, H^3, H^4, then their
// XORed 64-bit halves packed in two vectors (H/H^2 and H^3/H^4).
typedef struct {
  aesblocks4 p;
  uint8x16_t x01, x23;
} ghashpowers4;

// Precompute all powers and Karatsuba cross-product factors.
// The original H in TAesGcmEngine.state remains in normal GCM byte order.
void ghasharm_init(uint8_t* powers, const uint8_t* h)
{
  aesblocks4 p;
  p.b0 = vrbitq_u8(vld1q_u8(h));
  p.b1 = gf_square_reflected(p.b0);
  p.b2 = gf_mul_reflected(p.b1, p.b0);
  p.b3 = gf_square_reflected(p.b1);
  store4(powers, p);
  vst1q_u8(powers + 64, vextq_u8(gf_xor_halves(p.b0), gf_xor_halves(p.b1), 8));
  vst1q_u8(powers + 80, vextq_u8(gf_xor_halves(p.b2), gf_xor_halves(p.b3), 8));
}

// mORMot's accumulator D has its last multiplication deferred. Four calls
// D <- D*H xor C therefore become:
// D' = D*H^4 xor C0*H^3 xor C1*H^2 xor C2*H xor C3.
// XOR four unreduced 256-bit products and perform just one reduction.
// D and powers are reflected; input ciphertext remains in normal byte order.
static inline uint8x16_t ghash4(uint8x16_t d, aesblocks4 c, ghashpowers4 h)
{
  gf128prod p = gf_product(d, h.p.b3, h.x23, 1);
  gf_accumulate(&p, vrbitq_u8(c.b0), h.p.b2, h.x23, 0);
  gf_accumulate(&p, vrbitq_u8(c.b1), h.p.b1, h.x01, 1);
  gf_accumulate(&p, vrbitq_u8(c.b2), h.p.b0, h.x01, 0);
  return veorq_u8(gf_reduce_karatsuba(p), vrbitq_u8(c.b3));
}

// Authenticate full blocks, retaining the deferred GHASH state expected by
// internal_auth() and Final(). src must not overlap the 16-byte accumulator.
// Accept arbitrary full-block counts; short tails use the same multiplication.
void ghasharm4(uint8_t* ghv, const uint8_t* src, uintptr_t blocks,
               const uint8_t* powers)
{
  uint8x16_t d;
  ghashpowers4 h;
  if (!blocks)
    return;
  d = vrbitq_u8(vld1q_u8(ghv));
  h.p.b0 = vld1q_u8(powers);
  h.x01 = vld1q_u8(powers + 64);
  if (blocks >= 4)
  {
    h.p.b1 = vld1q_u8(powers + 16);
    h.p.b2 = vld1q_u8(powers + 32);
    h.p.b3 = vld1q_u8(powers + 48);
    h.x23 = vld1q_u8(powers + 80);
    do
    {
      d = ghash4(d, load4(src), h);
      src += 64;
      blocks -= 4;
    } while (blocks >= 4);
  }
  while (blocks)
  {
    d = gf_reduce_karatsuba(gf_product(d, h.p.b0, h.x01, 0));
    d = veorq_u8(d, vrbitq_u8(vld1q_u8(src)));
    src += 16;
    blocks--;
  }
  vst1q_u8(ghv, vrbitq_u8(d));
}

// Encrypt four new counters while hashing the previous four ciphertext
// blocks. Spread the independent unreduced products and reduction over
// the first five AES rounds (AES-128/192/256 all have at least 9 full rounds).
// Reuse the standalone CTR and GHASH arithmetic; only scheduling differs.
static inline aesblocks4 aesctr4_ghash(const uint8_t* keys, uint32_t rounds,
                                     uint32x4_t iv, uint32_t ctr,
                                     uint8x16_t* d, aesblocks4 c, ghashpowers4 h)
{
  aesblocks4 b = aesctr4_start(iv, ctr);
  gf128prod p;
  aes_round4(&b, vld1q_u8(keys));
  p = gf_product(*d, h.p.b3, h.x23, 1);
  aes_round4(&b, vld1q_u8(keys + 16));
  gf_accumulate(&p, vrbitq_u8(c.b0), h.p.b2, h.x23, 0);
  aes_round4(&b, vld1q_u8(keys + 32));
  gf_accumulate(&p, vrbitq_u8(c.b1), h.p.b1, h.x01, 1);
  aes_round4(&b, vld1q_u8(keys + 48));
  gf_accumulate(&p, vrbitq_u8(c.b2), h.p.b0, h.x01, 0);
  aes_round4(&b, vld1q_u8(keys + 64));
  *d = veorq_u8(gf_reduce_karatsuba(p), vrbitq_u8(c.b3));
  return aesctr4_finish(keys + 80, rounds - 5, b);
}

// Pipelined AES-GCM: four AES states + four previous ciphertext blocks.
// IV is the FIRST counter to encrypt and is read-only. ghv is deferred.
// encrypt is a 32-bit 0/1 (not Pascal Boolean); no vector ABI crosses language
// boundaries. For in-place decryption retain ciphertext before storing.
// Pascal handles partial blocks, AAD, counter advancement and tag verification.
void aesgcmarm4(const uint8_t* src, uint8_t* dst, uintptr_t groups,
                const uint8_t* keys, const uint8_t* iv, uint32_t rounds,
                uint8_t* ghv, const uint8_t* powers, uint32_t encrypt)
{
  ghashpowers4 h;
  aesblocks4 c, in, b;
  uint8x16_t d;
  uint32x4_t prefix;
  uint32_t ctr;
  if (!groups)
    return;
  h.p = load4(powers);
  h.x01 = vld1q_u8(powers + 64);
  h.x23 = vld1q_u8(powers + 80);
  d = vrbitq_u8(vld1q_u8(ghv));
  prefix = vreinterpretq_u32_u8(vld1q_u8(iv));
  ctr = __builtin_bswap32(load32(iv + 12));
  // Prime the pipeline; keep the ciphertext in vectors for the next group.
  b = aesctr4(keys, rounds, prefix, ctr);
  in = load4(src);
  b = xor4(b, in);
  c = encrypt ? b : in;
  store4(dst, b);
  while (--groups)
  {
    ctr += 4;
    src += 64;
    dst += 64;
    b = aesctr4_ghash(keys, rounds, prefix, ctr, &d, c, h);
    in = load4(src);
    b = xor4(b, in);
    c = encrypt ? b : in;
    store4(dst, b);
  }
  // Drain the pending ciphertext (also handles a single group).
  d = ghash4(d, c, h);
  vst1q_u8(ghv, vrbitq_u8(d));
}

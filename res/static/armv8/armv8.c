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
    if ((uint64_t)p & sizeof(uint32_t)) {
      CRC32W(crc, load32(p));
      p += sizeof(uint32_t);
      length -= sizeof(uint32_t);
    }
    if ((uint64_t)p & sizeof(uint16_t)) {
      CRC32H(crc, load16(p));
      p += sizeof(uint16_t);
      length -= sizeof(uint16_t);
    }
    if ((uint64_t)p & sizeof(uint8_t))
    {
      CRC32B(crc, *p);
      p++;
      length--;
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
    if ((uint64_t)p & sizeof(uint32_t)) {
      CRC32CW(crc, load32(p));
      p += sizeof(uint32_t);
      length -= sizeof(uint32_t);
    }
    if ((uint64_t)p & sizeof(uint16_t)) {
      CRC32CH(crc, load16(p));
      p += sizeof(uint16_t);
      length -= sizeof(uint16_t);
    }
    if ((uint64_t)p & sizeof(uint8_t))
    {
      CRC32CB(crc, *p);
      p++;
      length--;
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

static void aesencrypt(uint8_t* keys, uint32_t rounds,
                     const uint8_t* inBlock, uint8_t* outBlock)
{
  uint8x16_t block = vld1q_u8(inBlock);

  while (rounds > 1) // will be properly inlined in 128/192/256 functions below
  {
    block = vaesmcq_u8(vaeseq_u8(block, vld1q_u8(keys)));
    keys += 16;
    rounds--;
  }
  vst1q_u8(outBlock, veorq_u8(vaeseq_u8(block, vld1q_u8(keys)), vld1q_u8(keys+16)));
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

// GCM multiplication: a = a times b in GF(2^128)
void gf_mul_h_arm(unsigned char* a, const unsigned char* b )
{
	/* vector variables */
	uint8x16_t a_p, b_p; /* inputs */
	uint8x16_t z, p; /* constants */
	uint8x16_t r0, r1; /* full width multiply result (before reduction) */
	uint8x16_t t0, t1; /* temps */
	uint8x16_t c_p; /* output */

	/* reverse bits in each byte to convert from gcm format to little-little endian */
	a_p = vrbitq_u8( vld1q_u8( a ) );
	b_p = vrbitq_u8( vld1q_u8( b ) );

	/* polynomial multiply (128*128->256bit). See [GCM-WP] algorithms 3. */
	z = vdupq_n_u8( 0 );
	r0 = (uint8x16_t)vmull_low_p64( (poly64x2_t)a_p, (poly64x2_t)b_p );
	r1 = (uint8x16_t)vmull_high_p64( (poly64x2_t)a_p, (poly64x2_t)b_p );
	t0 = vextq_u8( b_p, b_p, 8 );
	t1 = (uint8x16_t)vmull_low_p64( (poly64x2_t)a_p, (poly64x2_t)t0 );
	t0 = (uint8x16_t)vmull_high_p64( (poly64x2_t)a_p, (poly64x2_t)t0 );
	t0 = veorq_u8( t0, t1 );
	t1 = vextq_u8( z, t0, 8 );
	r0 = veorq_u8( r0, t1 );
	t1 = vextq_u8( t0, z, 8 );
	r1 = veorq_u8( r1, t1 );

	/* polynomial reduction (256->128bit). See [GCM-WP] algorithms 5. */
	p = (uint8x16_t)vdupq_n_u64( 0x0000000000000087 );
	t0 = (uint8x16_t)vmull_high_p64( (poly64x2_t)r1, (poly64x2_t)p );
	t1 = vextq_u8( t0, z, 8 );
	r1 = veorq_u8( r1, t1 );
	t1 = vextq_u8( z, t0, 8 );
	r0 = veorq_u8( r0, t1 );
	t0 = (uint8x16_t)vmull_low_p64( (poly64x2_t)r1, (poly64x2_t)p );
	c_p = veorq_u8( r0, t0 );

	/* reverse bits in each byte to convert from little-little endian to gcm format */
	vst1q_u8( a, vrbitq_u8( c_p ) );
}

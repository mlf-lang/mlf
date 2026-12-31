/* Private SHA-256 implementation for exact build-plan binding. */
#ifndef MLF_BUILD_RUNNER_HASH_H
#define MLF_BUILD_RUNNER_HASH_H
static const uint32_t build_sha_constants[64] = {
      0x428a2f98,0x71374491,0xb5c0fbcf,0xe9b5dba5,0x3956c25b,0x59f111f1,0x923f82a4,0xab1c5ed5,
      0xd807aa98,0x12835b01,0x243185be,0x550c7dc3,0x72be5d74,0x80deb1fe,0x9bdc06a7,0xc19bf174,
      0xe49b69c1,0xefbe4786,0x0fc19dc6,0x240ca1cc,0x2de92c6f,0x4a7484aa,0x5cb0a9dc,0x76f988da,
      0x983e5152,0xa831c66d,0xb00327c8,0xbf597fc7,0xc6e00bf3,0xd5a79147,0x06ca6351,0x14292967,
      0x27b70a85,0x2e1b2138,0x4d2c6dfc,0x53380d13,0x650a7354,0x766a0abb,0x81c2c92e,0x92722c85,
      0xa2bfe8a1,0xa81a664b,0xc24b8b70,0xc76c51a3,0xd192e819,0xd6990624,0xf40e3585,0x106aa070,
      0x19a4c116,0x1e376c08,0x2748774c,0x34b0bcb5,0x391c0cb3,0x4ed8aa4a,0x5b9cca4f,0x682e6ff3,
      0x748f82ee,0x78a5636f,0x84c87814,0x8cc70208,0x90befffa,0xa4506ceb,0xbef9a3f7,0xc67178f2};
static uint32_t build_rotr(uint32_t x, unsigned n) { return (x>>n)|(x<<(32-n)); }

static inline uint32_t build_sha_load_be(const unsigned char *p) {
#if defined(__BYTE_ORDER__) && __BYTE_ORDER__ == __ORDER_LITTLE_ENDIAN__ && \
    (defined(__GNUC__) || defined(__clang__))
    uint32_t word;
    memcpy(&word, p, sizeof word);
    return __builtin_bswap32(word);
#else
    return ((uint32_t)p[0] << 24) | ((uint32_t)p[1] << 16) | ((uint32_t)p[2] << 8) | p[3];
#endif
}

/* A round writes the new e and a to the slots that rotate into those
 * positions. After eight rounds the original register order is restored. */
static inline void build_sha_round(uint32_t a, uint32_t b, uint32_t c, uint32_t *d,
                                   uint32_t e, uint32_t f, uint32_t g, uint32_t *h, uint32_t wk) {
    uint32_t sum1 = build_rotr(e, 6) ^ build_rotr(e, 11) ^ build_rotr(e, 25);
    uint32_t sum0 = build_rotr(a, 2) ^ build_rotr(a, 13) ^ build_rotr(a, 22);
    uint32_t choose = g ^ (e & (f ^ g));
    uint32_t majority = (a & b) ^ ((a ^ b) & c);
    uint32_t t = *h + sum1 + choose + wk;
    *d += t;
    *h = t + sum0 + majority;
}

/* Keep the state in registers across eight-round groups. */
#if defined(__GNUC__) || defined(__clang__)
#define MLF_SHA_INLINE static inline __attribute__((always_inline))
#else
#define MLF_SHA_INLINE static inline
#endif
MLF_SHA_INLINE void build_sha_eight(uint32_t state[8], const uint32_t wk[8]) {
    uint32_t a = state[0], b = state[1], c = state[2], d = state[3];
    uint32_t e = state[4], f = state[5], g = state[6], h = state[7];
    build_sha_round(a, b, c, &d, e, f, g, &h, wk[0]);
    build_sha_round(h, a, b, &c, d, e, f, &g, wk[1]);
    build_sha_round(g, h, a, &b, c, d, e, &f, wk[2]);
    build_sha_round(f, g, h, &a, b, c, d, &e, wk[3]);
    build_sha_round(e, f, g, &h, a, b, c, &d, wk[4]);
    build_sha_round(d, e, f, &g, h, a, b, &c, wk[5]);
    build_sha_round(c, d, e, &f, g, h, a, &b, wk[6]);
    build_sha_round(b, c, d, &e, f, g, h, &a, wk[7]);
    state[0] = a; state[1] = b; state[2] = c; state[3] = d;
    state[4] = e; state[5] = f; state[6] = g; state[7] = h;
}

MLF_SHA_INLINE void build_sha_scalar_eight(uint32_t state[8], uint32_t w[16], unsigned base) {
    uint32_t wk[8];
    for (unsigned j = 0; j < 8; ++j) {
        unsigned i = base + j;
        if (i >= 16) {
            /* W[i-16] is still in the slot about to be replaced. */
            uint32_t x = w[(i + 1) & 15], y = w[(i + 14) & 15];
            uint32_t s0 = build_rotr(x, 7) ^ build_rotr(x, 18) ^ (x >> 3);
            uint32_t s1 = build_rotr(y, 17) ^ build_rotr(y, 19) ^ (y >> 10);
            w[i & 15] += s0 + w[(i + 9) & 15] + s1;
        }
        wk[j] = w[i & 15] + build_sha_constants[i];
    }
    build_sha_eight(state, wk);
}
#undef MLF_SHA_INLINE

static void build_sha_block(uint32_t h[8], const unsigned char block[64]) {
    uint32_t state[8], w[16];
    memcpy(state, h, sizeof state);
    for (unsigned i = 0; i < 16; ++i) w[i] = build_sha_load_be(block + 4 * i);
    /* Constant offsets let the compiler resolve all ring indices. */
    build_sha_scalar_eight(state, w, 0);
    build_sha_scalar_eight(state, w, 8);
    build_sha_scalar_eight(state, w, 16);
    build_sha_scalar_eight(state, w, 24);
    build_sha_scalar_eight(state, w, 32);
    build_sha_scalar_eight(state, w, 40);
    build_sha_scalar_eight(state, w, 48);
    build_sha_scalar_eight(state, w, 56);
    for (unsigned i = 0; i < 8; ++i) h[i] += state[i];
}

#if defined(__x86_64__) && (defined(__GNUC__) || defined(__clang__)) && !defined(_MSC_VER) \
    && !defined(__APPLE__) && !defined(MLF_TEST_FORCE_PORTABLE_SHA256)
#include <cpuid.h>
#include <immintrin.h>
#define MLF_BUILD_X86_SHA256 1
enum { BUILD_SHA_UNKNOWN, BUILD_SHA_PROBING, BUILD_SHA_SCALAR, BUILD_SHA_SSSE3, BUILD_SHA_NI };

static int build_sha_backend(void) {
    /* Only the selector is shared. A concurrent caller can use scalar
     * while the first caller probes, without waiting or publishing data. */
    static int cached = BUILD_SHA_UNKNOWN;
    int mode = __atomic_load_n(&cached, __ATOMIC_RELAXED);
    if (mode != BUILD_SHA_UNKNOWN ||
        !__atomic_compare_exchange_n(&cached, &mode, BUILD_SHA_PROBING, 0,
                                     __ATOMIC_RELAXED, __ATOMIC_RELAXED)) return mode;
    unsigned eax, ebx, ecx, edx;
    if (__get_cpuid_count(7, 0, &eax, &ebx, &ecx, &edx) && (ebx & (1u << 29)))
        mode = BUILD_SHA_NI;
    else if (__get_cpuid(1, &eax, &ebx, &ecx, &edx) && (ecx & (1u << 9)))
        mode = BUILD_SHA_SSSE3;
    else
        mode = BUILD_SHA_SCALAR;
    __atomic_store_n(&cached, mode, __ATOMIC_RELAXED);
    return mode;
}

/* SHA256RNDS2 keeps two interleaved halves of the state. The four words
 * in each message vector are consecutive SHA-256 rounds, earliest first. */
__attribute__((target("sha,sse2")))
static void build_sha_blocks_x86(uint32_t h[8], const unsigned char *data, size_t blocks) {
    __m128i abef = _mm_set_epi32(h[0], h[1], h[4], h[5]);
    __m128i cdgh = _mm_set_epi32(h[2], h[3], h[6], h[7]);
    for (size_t block = 0; block < blocks; ++block, data += 64) {
        __m128i msg[4];
        const __m128i previous_abef = abef, previous_cdgh = cdgh;
        for (unsigned quarter = 0; quarter < 16; ++quarter) {
            unsigned slot = quarter & 3;
            if (quarter < 4) {
                uint32_t words[4];
                memcpy(words, data + 16 * quarter, sizeof(words));
                msg[slot] = _mm_set_epi32(__builtin_bswap32(words[3]), __builtin_bswap32(words[2]),
                                          __builtin_bswap32(words[1]), __builtin_bswap32(words[0]));
            } else {
                __m128i last = msg[(slot + 3) & 3];
                __m128i middle = _mm_or_si128(_mm_srli_si128(msg[(slot + 2) & 3], 4),
                                              _mm_slli_si128(last, 12));
                __m128i next = _mm_sha256msg1_epu32(msg[slot], msg[(slot + 1) & 3]);
                msg[slot] = _mm_sha256msg2_epu32(_mm_add_epi32(next, middle), last);
            }
            __m128i constants;
            memcpy(&constants, build_sha_constants + 4 * quarter, sizeof constants);
            __m128i rounds = _mm_add_epi32(constants, msg[slot]);
            cdgh = _mm_sha256rnds2_epu32(cdgh, abef, rounds);
            abef = _mm_sha256rnds2_epu32(abef, cdgh, _mm_srli_si128(rounds, 8));
        }
        abef = _mm_add_epi32(abef, previous_abef);
        cdgh = _mm_add_epi32(cdgh, previous_cdgh);
    }
    uint32_t first[4], second[4];
    memcpy(first, &abef, sizeof first);
    memcpy(second, &cdgh, sizeof second);
    h[0] = first[3]; h[1] = first[2]; h[2] = second[3]; h[3] = second[2];
    h[4] = first[1]; h[5] = first[0]; h[6] = second[1]; h[7] = second[0];
}

/* Four consecutive schedule words, earliest in the low lane. */
__attribute__((target("ssse3")))
static inline __m128i build_sha_rotr4(__m128i x, int n) {
    return _mm_or_si128(_mm_srli_epi32(x, n), _mm_slli_epi32(x, 32 - n));
}

__attribute__((target("ssse3")))
static inline __m128i build_sha_sigma1(__m128i x) {
    return _mm_xor_si128(_mm_xor_si128(build_sha_rotr4(x, 17), build_sha_rotr4(x, 19)),
                         _mm_srli_epi32(x, 10));
}

__attribute__((target("ssse3")))
static inline __m128i build_sha_next4(__m128i a, __m128i b, __m128i c, __m128i d) {
    __m128i x = _mm_alignr_epi8(b, a, 4);  /* W[i-15..i-12] */
    __m128i y = _mm_alignr_epi8(d, c, 4);  /* W[i-7..i-4] */
    __m128i s0 = _mm_xor_si128(_mm_xor_si128(build_sha_rotr4(x, 7), build_sha_rotr4(x, 18)),
                               _mm_srli_epi32(x, 3));
    __m128i sum = _mm_add_epi32(_mm_add_epi32(a, y), s0);
    /* W[i-2] and W[i-1] complete the low pair. Those two new words
     * in turn supply the missing sigma1 terms for the high pair. */
    sum = _mm_add_epi32(sum, build_sha_sigma1(_mm_srli_si128(d, 8)));
    return _mm_add_epi32(sum, build_sha_sigma1(_mm_slli_si128(sum, 8)));
}

__attribute__((target("ssse3"), always_inline))
static inline void build_sha_vector_eight(uint32_t state[8], __m128i x, __m128i y, unsigned i) {
    __m128i k0, k1;
    uint32_t wk[8];
    memcpy(&k0, build_sha_constants + i, sizeof k0);
    memcpy(&k1, build_sha_constants + i + 4, sizeof k1);
    x = _mm_add_epi32(x, k0);
    y = _mm_add_epi32(y, k1);
    memcpy(wk, &x, sizeof x);
    memcpy(wk + 4, &y, sizeof y);
    build_sha_eight(state, wk);
}

__attribute__((target("ssse3")))
static void build_sha_blocks_ssse3(uint32_t h[8], const unsigned char *data, size_t blocks) {
    const __m128i swap = _mm_setr_epi8(3,2,1,0, 7,6,5,4, 11,10,9,8, 15,14,13,12);
    for (size_t block = 0; block < blocks; ++block, data += 64) {
        uint32_t state[8];
        __m128i w[4];
        memcpy(state, h, sizeof state);
        memcpy(w, data, sizeof w);
        for (unsigned i = 0; i < 4; ++i) w[i] = _mm_shuffle_epi8(w[i], swap);
        build_sha_vector_eight(state, w[0], w[1], 0);
        build_sha_vector_eight(state, w[2], w[3], 8);
        for (unsigned i = 16; i < 64; i += 16) {
            w[0] = build_sha_next4(w[0], w[1], w[2], w[3]);
            w[1] = build_sha_next4(w[1], w[2], w[3], w[0]);
            build_sha_vector_eight(state, w[0], w[1], i);
            w[2] = build_sha_next4(w[2], w[3], w[0], w[1]);
            w[3] = build_sha_next4(w[3], w[0], w[1], w[2]);
            build_sha_vector_eight(state, w[2], w[3], i + 8);
        }
        for (unsigned i = 0; i < 8; ++i) h[i] += state[i];
    }
}
#endif

/* Consume only complete blocks. Stream and buffer callers retain their own
 * tails and length padding. Small inputs avoid the x86 feature query. */
static size_t build_sha_full_blocks(uint32_t h[8], const unsigned char *bytes, size_t length) {
    size_t complete = length - length % 64;
#if defined(MLF_BUILD_X86_SHA256)
    if (length >= 1024) {
        int mode = build_sha_backend();
        if (mode == BUILD_SHA_NI) {
            build_sha_blocks_x86(h, bytes, complete / 64);
            return complete;
        }
        if (mode == BUILD_SHA_SSSE3) {
            build_sha_blocks_ssse3(h, bytes, complete / 64);
            return complete;
        }
    }
#endif
    for (size_t pos = 0; pos < complete; pos += 64) {
        build_sha_block(h, bytes + pos);
    }
    return complete;
}

#if defined(__APPLE__) && !defined(MLF_TEST_FORCE_PORTABLE_SHA256)
#include <CommonCrypto/CommonDigest.h>
#define MLF_SHA_COMMON_CRYPTO 1
#endif

typedef struct {
    uint64_t total;
    uint32_t h[8];
    unsigned char tail[64];
#ifdef MLF_SHA_COMMON_CRYPTO
    CC_SHA256_CTX apple;
    int use_apple;
#endif
} MlfSha256Ctx;

static void mlf_sha256_init(MlfSha256Ctx *ctx) {
    *ctx = (MlfSha256Ctx){.h = {0x6a09e667,0xbb67ae85,0x3c6ef372,0xa54ff53a,
                               0x510e527f,0x9b05688c,0x1f83d9ab,0x5be0cd19}};
#ifdef MLF_SHA_COMMON_CRYPTO
    ctx->use_apple = CC_SHA256_Init(&ctx->apple);
#endif
}

/* Retain at most one partial block. Reject length overflow before mutating
 * the context, including when a caller feeds the same slice repeatedly. */
static int mlf_sha256_update(MlfSha256Ctx *ctx, const unsigned char *bytes, size_t length) {
    if (!length) return 1;
    if (length > UINT64_MAX / 8 - ctx->total) return 0;
#ifdef MLF_SHA_COMMON_CRYPTO
    if (ctx->use_apple) {
        CC_SHA256_CTX next = ctx->apple;
        for (size_t offset = 0; offset < length;) {
            size_t count = length - offset;
            if (count > 65536) count = 65536;
            if (!CC_SHA256_Update(&next, bytes + offset, (CC_LONG)count)) return 0;
            offset += count;
        }
        ctx->apple = next;
        ctx->total += length;
        return 1;
    }
#endif
    size_t used = (size_t)(ctx->total % 64);
    ctx->total += length;
    if (used) {
        size_t take = length < 64 - used ? length : 64 - used;
        memcpy(ctx->tail + used, bytes, take);
        if (take < 64 - used) return 1;
        build_sha_block(ctx->h, ctx->tail);
        bytes += take;
        length -= take;
    }
    size_t complete = build_sha_full_blocks(ctx->h, bytes, length);
    if (complete < length) memcpy(ctx->tail, bytes + complete, length - complete);
    return 1;
}

static int mlf_sha256_final(MlfSha256Ctx *ctx, char hex[65]) {
#ifdef MLF_SHA_COMMON_CRYPTO
    if (ctx->use_apple) {
        static const char digits[] = "0123456789abcdef";
        unsigned char digest[CC_SHA256_DIGEST_LENGTH];
        if (!CC_SHA256_Final(digest, &ctx->apple)) return 0;
        for (size_t i = 0; i < sizeof(digest); ++i) {
            hex[2*i] = digits[digest[i] >> 4];
            hex[2*i+1] = digits[digest[i] & 15];
        }
        hex[64] = 0;
        return 1;
    }
#endif
    size_t used = (size_t)(ctx->total % 64), size = used < 56 ? 64 : 128;
    unsigned char tail[128] = {0};
    memcpy(tail, ctx->tail, used);
    tail[used] = 128;
    uint64_t bits = ctx->total * 8;
    for (int i = 0; i < 8; ++i) tail[size-1-i] = (unsigned char)(bits >> (8*i));
    build_sha_block(ctx->h, tail);
    if (size == 128) build_sha_block(ctx->h, tail + 64);
    for (int i = 0; i < 8; ++i) snprintf(hex + 8*i, 9, "%08" PRIx32, ctx->h[i]);
    return 1;
}

static void build_hash(const unsigned char *bytes, size_t length, char hex[65]) {
    MlfSha256Ctx ctx;
    mlf_sha256_init(&ctx);
    if (mlf_sha256_update(&ctx, bytes, length) && mlf_sha256_final(&ctx, hex)) return;
#ifdef MLF_SHA_COMMON_CRYPTO
    /* A one-shot caller still owns the input and can retry in software. */
    mlf_sha256_init(&ctx);
    ctx.use_apple = 0;
    if (mlf_sha256_update(&ctx, bytes, length) && mlf_sha256_final(&ctx, hex)) return;
#endif
    abort(); /* An in-memory object cannot exceed SHA-256's bit length limit. */
}
#ifndef MLF_CRC32_H
#define MLF_CRC32_H
/* CRC32/ISO-HDLC, reflected polynomial 0xedb88320, initial/final XOR all ones.
 * The caller validates zero_start <= length and zero_count <= length-zero_start.
 * Read the whole array, treating that range as zero without changing its bytes.
 * Corruption detection only: this does not replace content hashes or signatures.
 */
#include <stdint.h>
#include <stddef.h>
#if defined(__aarch64__) && defined(__ARM_FEATURE_CRC32) && defined(__AARCH64EL__)
#include <arm_acle.h>
#include <string.h>

/* CRC32X consumes each word least-significant byte first. Only load complete
 * words inside the current segment, since the zero range may be unaligned. */
static inline uint32_t mlf_crc32_zeros(const unsigned char *bytes, size_t length,
                                       size_t zero_start, size_t zero_count) {
  uint32_t crc = 0xffffffffu;
  size_t i = 0, end = zero_start + zero_count;
  for (;;) {
    while (zero_start - i >= sizeof(uint64_t)) {
      uint64_t word;
      memcpy(&word, bytes + i, sizeof(word));
      crc = __crc32d(crc, word);
      i += sizeof(word);
    }
    while (i < zero_start) crc = __crc32b(crc, bytes[i++]);
    if (i == length) break;
    while (end - i >= sizeof(uint64_t)) {
      crc = __crc32d(crc, 0);
      i += sizeof(uint64_t);
    }
    while (i < end) { crc = __crc32b(crc, 0); ++i; }
    zero_start = length;
  }
  return crc ^ 0xffffffffu;
}
#else
static const uint32_t mlf_crc32_table[256] = {
  0x0u, 0x77073096u, 0xee0e612cu, 0x990951bau, 0x76dc419u, 0x706af48fu, 0xe963a535u, 0x9e6495a3u,
  0xedb8832u, 0x79dcb8a4u, 0xe0d5e91eu, 0x97d2d988u, 0x9b64c2bu, 0x7eb17cbdu, 0xe7b82d07u, 0x90bf1d91u,
  0x1db71064u, 0x6ab020f2u, 0xf3b97148u, 0x84be41deu, 0x1adad47du, 0x6ddde4ebu, 0xf4d4b551u, 0x83d385c7u,
  0x136c9856u, 0x646ba8c0u, 0xfd62f97au, 0x8a65c9ecu, 0x14015c4fu, 0x63066cd9u, 0xfa0f3d63u, 0x8d080df5u,
  0x3b6e20c8u, 0x4c69105eu, 0xd56041e4u, 0xa2677172u, 0x3c03e4d1u, 0x4b04d447u, 0xd20d85fdu, 0xa50ab56bu,
  0x35b5a8fau, 0x42b2986cu, 0xdbbbc9d6u, 0xacbcf940u, 0x32d86ce3u, 0x45df5c75u, 0xdcd60dcfu, 0xabd13d59u,
  0x26d930acu, 0x51de003au, 0xc8d75180u, 0xbfd06116u, 0x21b4f4b5u, 0x56b3c423u, 0xcfba9599u, 0xb8bda50fu,
  0x2802b89eu, 0x5f058808u, 0xc60cd9b2u, 0xb10be924u, 0x2f6f7c87u, 0x58684c11u, 0xc1611dabu, 0xb6662d3du,
  0x76dc4190u, 0x1db7106u, 0x98d220bcu, 0xefd5102au, 0x71b18589u, 0x6b6b51fu, 0x9fbfe4a5u, 0xe8b8d433u,
  0x7807c9a2u, 0xf00f934u, 0x9609a88eu, 0xe10e9818u, 0x7f6a0dbbu, 0x86d3d2du, 0x91646c97u, 0xe6635c01u,
  0x6b6b51f4u, 0x1c6c6162u, 0x856530d8u, 0xf262004eu, 0x6c0695edu, 0x1b01a57bu, 0x8208f4c1u, 0xf50fc457u,
  0x65b0d9c6u, 0x12b7e950u, 0x8bbeb8eau, 0xfcb9887cu, 0x62dd1ddfu, 0x15da2d49u, 0x8cd37cf3u, 0xfbd44c65u,
  0x4db26158u, 0x3ab551ceu, 0xa3bc0074u, 0xd4bb30e2u, 0x4adfa541u, 0x3dd895d7u, 0xa4d1c46du, 0xd3d6f4fbu,
  0x4369e96au, 0x346ed9fcu, 0xad678846u, 0xda60b8d0u, 0x44042d73u, 0x33031de5u, 0xaa0a4c5fu, 0xdd0d7cc9u,
  0x5005713cu, 0x270241aau, 0xbe0b1010u, 0xc90c2086u, 0x5768b525u, 0x206f85b3u, 0xb966d409u, 0xce61e49fu,
  0x5edef90eu, 0x29d9c998u, 0xb0d09822u, 0xc7d7a8b4u, 0x59b33d17u, 0x2eb40d81u, 0xb7bd5c3bu, 0xc0ba6cadu,
  0xedb88320u, 0x9abfb3b6u, 0x3b6e20cu, 0x74b1d29au, 0xead54739u, 0x9dd277afu, 0x4db2615u, 0x73dc1683u,
  0xe3630b12u, 0x94643b84u, 0xd6d6a3eu, 0x7a6a5aa8u, 0xe40ecf0bu, 0x9309ff9du, 0xa00ae27u, 0x7d079eb1u,
  0xf00f9344u, 0x8708a3d2u, 0x1e01f268u, 0x6906c2feu, 0xf762575du, 0x806567cbu, 0x196c3671u, 0x6e6b06e7u,
  0xfed41b76u, 0x89d32be0u, 0x10da7a5au, 0x67dd4accu, 0xf9b9df6fu, 0x8ebeeff9u, 0x17b7be43u, 0x60b08ed5u,
  0xd6d6a3e8u, 0xa1d1937eu, 0x38d8c2c4u, 0x4fdff252u, 0xd1bb67f1u, 0xa6bc5767u, 0x3fb506ddu, 0x48b2364bu,
  0xd80d2bdau, 0xaf0a1b4cu, 0x36034af6u, 0x41047a60u, 0xdf60efc3u, 0xa867df55u, 0x316e8eefu, 0x4669be79u,
  0xcb61b38cu, 0xbc66831au, 0x256fd2a0u, 0x5268e236u, 0xcc0c7795u, 0xbb0b4703u, 0x220216b9u, 0x5505262fu,
  0xc5ba3bbeu, 0xb2bd0b28u, 0x2bb45a92u, 0x5cb36a04u, 0xc2d7ffa7u, 0xb5d0cf31u, 0x2cd99e8bu, 0x5bdeae1du,
  0x9b64c2b0u, 0xec63f226u, 0x756aa39cu, 0x26d930au, 0x9c0906a9u, 0xeb0e363fu, 0x72076785u, 0x5005713u,
  0x95bf4a82u, 0xe2b87a14u, 0x7bb12baeu, 0xcb61b38u, 0x92d28e9bu, 0xe5d5be0du, 0x7cdcefb7u, 0xbdbdf21u,
  0x86d3d2d4u, 0xf1d4e242u, 0x68ddb3f8u, 0x1fda836eu, 0x81be16cdu, 0xf6b9265bu, 0x6fb077e1u, 0x18b74777u,
  0x88085ae6u, 0xff0f6a70u, 0x66063bcau, 0x11010b5cu, 0x8f659effu, 0xf862ae69u, 0x616bffd3u, 0x166ccf45u,
  0xa00ae278u, 0xd70dd2eeu, 0x4e048354u, 0x3903b3c2u, 0xa7672661u, 0xd06016f7u, 0x4969474du, 0x3e6e77dbu,
  0xaed16a4au, 0xd9d65adcu, 0x40df0b66u, 0x37d83bf0u, 0xa9bcae53u, 0xdebb9ec5u, 0x47b2cf7fu, 0x30b5ffe9u,
  0xbdbdf21cu, 0xcabac28au, 0x53b39330u, 0x24b4a3a6u, 0xbad03605u, 0xcdd70693u, 0x54de5729u, 0x23d967bfu,
  0xb3667a2eu, 0xc4614ab8u, 0x5d681b02u, 0x2a6f2b94u, 0xb40bbe37u, 0xc30c8ea1u, 0x5a05df1bu, 0x2d02ef8du
};
static inline uint32_t mlf_crc32_zeros(const unsigned char *bytes, size_t length, size_t zero_start, size_t zero_count) {
  uint32_t crc = 0xffffffffu;
  size_t i = 0, end = zero_start + zero_count;
  while (i < zero_start) { crc = (crc >> 8) ^ mlf_crc32_table[(crc ^ bytes[i]) & 255u]; ++i; }
  while (i < end) { crc = (crc >> 8) ^ mlf_crc32_table[crc & 255u]; ++i; }
  while (i < length) { crc = (crc >> 8) ^ mlf_crc32_table[(crc ^ bytes[i]) & 255u]; ++i; }
  return crc ^ 0xffffffffu;
}
#endif

#endif

#endif

#define _GNU_SOURCE 1

#include "pia_runtime.h"
#include "pia_runtime_internal.h"
#include <dlfcn.h>
#include <limits.h>
#include <stdio.h>
#include <pthread.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

/* Cryptographic primitives (SHA-256/HMAC/PBKDF2, ChaCha20-Poly1305
   and streaming variants, Argon2id via libsodium, Ed25519/X25519
   via libcrypto EVP), split from pia_runtime.c. */

/* Cryptographic primitives behind `std_crypto`: SHA-256 (FIPS 180-4),
   HMAC (RFC 2104), PBKDF2 (RFC 2898), OS randomness, and ChaCha20-Poly1305
   AEAD (RFC 8439). Keys, digests, and ciphertexts travel as
   length-preserved binary strings; only validated parameter shapes are
   `Err`, never aborts, and authentication failure is an `Err` that
   releases no plaintext. */
#define PIA_MAX_RANDOM_BYTES ((size_t)1024 * 1024)
#define PIA_PBKDF2_MAX_ITERATIONS 10000000LL
#define PIA_PBKDF2_MAX_DKLEN 1024LL

typedef struct {
    uint32_t state[8];
    uint64_t bit_length;
    unsigned char buffer[64];
    size_t buffer_len;
    int refs;
    int dead;
} PiaSha256;

static const uint32_t pia_sha256_k[64] = {
    0x428a2f98U, 0x71374491U, 0xb5c0fbcfU, 0xe9b5dba5U, 0x3956c25bU,
    0x59f111f1U, 0x923f82a4U, 0xab1c5ed5U, 0xd807aa98U, 0x12835b01U,
    0x243185beU, 0x550c7dc3U, 0x72be5d74U, 0x80deb1feU, 0x9bdc06a7U,
    0xc19bf174U, 0xe49b69c1U, 0xefbe4786U, 0x0fc19dc6U, 0x240ca1ccU,
    0x2de92c6fU, 0x4a7484aaU, 0x5cb0a9dcU, 0x76f988daU, 0x983e5152U,
    0xa831c66dU, 0xb00327c8U, 0xbf597fc7U, 0xc6e00bf3U, 0xd5a79147U,
    0x06ca6351U, 0x14292967U, 0x27b70a85U, 0x2e1b2138U, 0x4d2c6dfcU,
    0x53380d13U, 0x650a7354U, 0x766a0abbU, 0x81c2c92eU, 0x92722c85U,
    0xa2bfe8a1U, 0xa81a664bU, 0xc24b8b70U, 0xc76c51a3U, 0xd192e819U,
    0xd6990624U, 0xf40e3585U, 0x106aa070U, 0x19a4c116U, 0x1e376c08U,
    0x2748774cU, 0x34b0bcb5U, 0x391c0cb3U, 0x4ed8aa4aU, 0x5b9cca4fU,
    0x682e6ff3U, 0x748f82eeU, 0x78a5636fU, 0x84c87814U, 0x8cc70208U,
    0x90befffaU, 0xa4506cebU, 0xbef9a3f7U, 0xc67178f2U};

static uint32_t pia_rotr32(uint32_t value, unsigned bits) {
    return (value >> bits) | (value << (32U - bits));
}

static uint32_t pia_load32_be(const unsigned char *bytes) {
    return ((uint32_t)bytes[0] << 24) | ((uint32_t)bytes[1] << 16) |
           ((uint32_t)bytes[2] << 8) | (uint32_t)bytes[3];
}

static uint32_t pia_load32_le(const unsigned char *bytes) {
    return (uint32_t)bytes[0] | ((uint32_t)bytes[1] << 8) |
           ((uint32_t)bytes[2] << 16) | ((uint32_t)bytes[3] << 24);
}

static void pia_store32_be(unsigned char *bytes, uint32_t value) {
    bytes[0] = (unsigned char)(value >> 24);
    bytes[1] = (unsigned char)(value >> 16);
    bytes[2] = (unsigned char)(value >> 8);
    bytes[3] = (unsigned char)value;
}

static void pia_store32_le(unsigned char *bytes, uint32_t value) {
    bytes[0] = (unsigned char)value;
    bytes[1] = (unsigned char)(value >> 8);
    bytes[2] = (unsigned char)(value >> 16);
    bytes[3] = (unsigned char)(value >> 24);
}

static void pia_sha256_transform(PiaSha256 *ctx,
                                 const unsigned char block[64]) {
    uint32_t w[64];
    uint32_t a, b, c, d, e, f, g, h;
    int index = 0;
    for (index = 0; index < 16; index++) {
        w[index] = pia_load32_be(block + index * 4);
    }
    for (index = 16; index < 64; index++) {
        uint32_t s0 = pia_rotr32(w[index - 15], 7) ^
                      pia_rotr32(w[index - 15], 18) ^ (w[index - 15] >> 3);
        uint32_t s1 = pia_rotr32(w[index - 2], 17) ^
                      pia_rotr32(w[index - 2], 19) ^ (w[index - 2] >> 10);
        w[index] = w[index - 16] + s0 + w[index - 7] + s1;
    }
    a = ctx->state[0];
    b = ctx->state[1];
    c = ctx->state[2];
    d = ctx->state[3];
    e = ctx->state[4];
    f = ctx->state[5];
    g = ctx->state[6];
    h = ctx->state[7];
    for (index = 0; index < 64; index++) {
        uint32_t big_s1 = pia_rotr32(e, 6) ^ pia_rotr32(e, 11) ^
                          pia_rotr32(e, 25);
        uint32_t ch = (e & f) ^ (~e & g);
        uint32_t temp1 = h + big_s1 + ch + pia_sha256_k[index] + w[index];
        uint32_t big_s0 = pia_rotr32(a, 2) ^ pia_rotr32(a, 13) ^
                          pia_rotr32(a, 22);
        uint32_t maj = (a & b) ^ (a & c) ^ (b & c);
        uint32_t temp2 = big_s0 + maj;
        h = g;
        g = f;
        f = e;
        e = d + temp1;
        d = c;
        c = b;
        b = a;
        a = temp1 + temp2;
    }
    ctx->state[0] += a;
    ctx->state[1] += b;
    ctx->state[2] += c;
    ctx->state[3] += d;
    ctx->state[4] += e;
    ctx->state[5] += f;
    ctx->state[6] += g;
    ctx->state[7] += h;
}

static void pia_sha256_init(PiaSha256 *ctx) {
    ctx->state[0] = 0x6a09e667U;
    ctx->state[1] = 0xbb67ae85U;
    ctx->state[2] = 0x3c6ef372U;
    ctx->state[3] = 0xa54ff53aU;
    ctx->state[4] = 0x510e527fU;
    ctx->state[5] = 0x9b05688cU;
    ctx->state[6] = 0x1f83d9abU;
    ctx->state[7] = 0x5be0cd19U;
    ctx->bit_length = 0;
    ctx->buffer_len = 0;
}

static void pia_sha256_update(PiaSha256 *ctx, const unsigned char *data,
                              size_t len) {
    if (len == 0) return;
    ctx->bit_length += (uint64_t)len * 8ULL;
    while (len > 0) {
        size_t take = 64 - ctx->buffer_len;
        if (take > len) take = len;
        memcpy(ctx->buffer + ctx->buffer_len, data, take);
        ctx->buffer_len += take;
        data += take;
        len -= take;
        if (ctx->buffer_len == 64) {
            pia_sha256_transform(ctx, ctx->buffer);
            ctx->buffer_len = 0;
        }
    }
}

static void pia_sha256_final(PiaSha256 *ctx, unsigned char out[32]) {
    uint64_t bits = ctx->bit_length;
    int index = 0;
    ctx->buffer[ctx->buffer_len++] = 0x80;
    if (ctx->buffer_len > 56) {
        while (ctx->buffer_len < 64) ctx->buffer[ctx->buffer_len++] = 0;
        pia_sha256_transform(ctx, ctx->buffer);
        ctx->buffer_len = 0;
    }
    while (ctx->buffer_len < 56) ctx->buffer[ctx->buffer_len++] = 0;
    for (index = 0; index < 8; index++) {
        ctx->buffer[56 + index] =
            (unsigned char)(bits >> (56 - index * 8));
    }
    pia_sha256_transform(ctx, ctx->buffer);
    for (index = 0; index < 8; index++) {
        pia_store32_be(out + index * 4, ctx->state[index]);
    }
}

static void pia_sha256_digest(const unsigned char *data, size_t len,
                              unsigned char out[32]) {
    PiaSha256 ctx;
    pia_sha256_init(&ctx);
    pia_sha256_update(&ctx, data, len);
    pia_sha256_final(&ctx, out);
}

static void pia_hmac_sha256_parts(const unsigned char *key, size_t key_len,
                                  const unsigned char *first, size_t first_len,
                                  const unsigned char *second,
                                  size_t second_len,
                                  unsigned char out[32]) {
    unsigned char key_block[64];
    unsigned char inner[32];
    unsigned char pads[64];
    PiaSha256 ctx;
    size_t index = 0;
    memset(key_block, 0, sizeof(key_block));
    if (key_len > 64) {
        pia_sha256_digest(key, key_len, key_block);
    } else if (key_len > 0) {
        memcpy(key_block, key, key_len);
    }
    for (index = 0; index < 64; index++) {
        pads[index] = (unsigned char)(key_block[index] ^ 0x36);
    }
    pia_sha256_init(&ctx);
    pia_sha256_update(&ctx, pads, 64);
    pia_sha256_update(&ctx, first, first_len);
    pia_sha256_update(&ctx, second, second_len);
    pia_sha256_final(&ctx, inner);
    for (index = 0; index < 64; index++) {
        pads[index] = (unsigned char)(key_block[index] ^ 0x5c);
    }
    pia_sha256_init(&ctx);
    pia_sha256_update(&ctx, pads, 64);
    pia_sha256_update(&ctx, inner, 32);
    pia_sha256_final(&ctx, out);
}

void pia_require_str(PValue value, const char *operation) {
    if (value.tag != P_STR) pia_fail2(operation, "requires str");
}

PValue pia_sha256(PValue data) {
    unsigned char digest[32];
    pia_require_str(data, "sha256");
    pia_sha256_digest((const unsigned char *)data.data, data.len, digest);
    return pia_str_len((const char *)digest, 32);
}

PValue pia_hmac_sha256(PValue key, PValue data) {
    unsigned char digest[32];
    pia_require_str(key, "hmac_sha256");
    pia_require_str(data, "hmac_sha256");
    pia_hmac_sha256_parts((const unsigned char *)key.data, key.len,
                          (const unsigned char *)data.data, data.len, NULL, 0,
                          digest);
    return pia_str_len((const char *)digest, 32);
}

PValue pia_pbkdf2_sha256(PValue password, PValue salt, PValue iterations_value,
                         PValue dklen_value) {
    PiaBuf output;
    long long iterations = 0;
    long long dklen = 0;
    long long produced = 0;
    uint32_t block_index = 1;
    if (iterations_value.tag != P_INT || dklen_value.tag != P_INT) {
        pia_fail("pbkdf2_sha256 requires int iterations and length");
    }
    iterations = iterations_value.int_value;
    dklen = dklen_value.int_value;
    pia_require_str(password, "pbkdf2_sha256");
    pia_require_str(salt, "pbkdf2_sha256");
    if (iterations < 1 || iterations > PIA_PBKDF2_MAX_ITERATIONS) {
        return pia_err_value(pia_str("invalid iteration count"));
    }
    if (dklen < 1 || dklen > PIA_PBKDF2_MAX_DKLEN) {
        return pia_err_value(pia_str("invalid derived key length"));
    }
    pia_buf_init(&output);
    while (produced < dklen) {
        unsigned char counter_be[4];
        unsigned char u[32];
        unsigned char t[32];
        long long round = 0;
        size_t take = 0;
        size_t index = 0;
        pia_store32_be(counter_be, block_index);
        pia_hmac_sha256_parts((const unsigned char *)password.data,
                              password.len,
                              (const unsigned char *)salt.data, salt.len,
                              counter_be, 4, u);
        memcpy(t, u, 32);
        for (round = 1; round < iterations; round++) {
            pia_hmac_sha256_parts((const unsigned char *)password.data,
                                  password.len, u, 32, NULL, 0, u);
            for (index = 0; index < 32; index++) {
                t[index] = (unsigned char)(t[index] ^ u[index]);
            }
        }
        take = (size_t)((dklen - produced) < 32 ? (dklen - produced) : 32);
        pia_buf_add_len(&output, (const char *)t, take);
        produced += (long long)take;
        block_index++;
    }
    return pia_ok_value(pia_buf_to_str(&output));
}

int pia_fill_random(unsigned char *out, size_t len) {
    FILE *source = fopen("/dev/urandom", "rb");
    size_t got = 0;
    if (source == NULL) return 0;
    while (got < len) {
        size_t count = fread(out + got, 1, len - got, source);
        if (count == 0) {
            (void)fclose(source);
            return 0;
        }
        got += count;
    }
    (void)fclose(source);
    return 1;
}


PValue pia_crypto_random_bytes(PValue count_value) {
    PiaBuf buffer;
    size_t wanted = 0;
    pia_buf_init(&buffer);
    if (count_value.tag != P_INT) pia_fail("random_bytes requires int count");
    if (count_value.int_value < 0 ||
        count_value.int_value > (long long)PIA_MAX_RANDOM_BYTES) {
        return pia_err_value(pia_str("invalid random byte count"));
    }
    wanted = (size_t)count_value.int_value;
    if (wanted == 0) return pia_ok_value(pia_str_len("", 0));
    pia_buf_grow(&buffer, wanted);
    if (!pia_fill_random((unsigned char *)buffer.data, wanted)) {
        if (buffer.data != NULL) pia_gc_free(buffer.data);
        return pia_err_value(pia_str("no OS randomness source available"));
    }
    buffer.len = wanted;
    buffer.data[wanted] = '\0';
    return pia_ok_value(pia_buf_to_str(&buffer));
}

static uint32_t pia_rotl32(uint32_t value, unsigned bits) {
    return (value << bits) | (value >> (32U - bits));
}

static void pia_quarter_round(uint32_t state[16], int a, int b, int c,
                              int d) {
    state[a] += state[b];
    state[d] ^= state[a];
    state[d] = pia_rotl32(state[d], 16);
    state[c] += state[d];
    state[b] ^= state[c];
    state[b] = pia_rotl32(state[b], 12);
    state[a] += state[b];
    state[d] ^= state[a];
    state[d] = pia_rotl32(state[d], 8);
    state[c] += state[d];
    state[b] ^= state[c];
    state[b] = pia_rotl32(state[b], 7);
}

static void pia_chacha20_block(const unsigned char key[32],
                               const unsigned char nonce[12],
                               uint32_t counter, unsigned char out[64]) {
    uint32_t state[16];
    uint32_t working[16];
    int index = 0;
    int round = 0;
    state[0] = 0x61707865U;
    state[1] = 0x3320646eU;
    state[2] = 0x79622d32U;
    state[3] = 0x6b206574U;
    for (index = 0; index < 8; index++) {
        state[4 + index] = pia_load32_le(key + index * 4);
    }
    state[12] = counter;
    state[13] = pia_load32_le(nonce);
    state[14] = pia_load32_le(nonce + 4);
    state[15] = pia_load32_le(nonce + 8);
    memcpy(working, state, sizeof(state));
    for (round = 0; round < 10; round++) {
        pia_quarter_round(working, 0, 4, 8, 12);
        pia_quarter_round(working, 1, 5, 9, 13);
        pia_quarter_round(working, 2, 6, 10, 14);
        pia_quarter_round(working, 3, 7, 11, 15);
        pia_quarter_round(working, 0, 5, 10, 15);
        pia_quarter_round(working, 1, 6, 11, 12);
        pia_quarter_round(working, 2, 7, 8, 13);
        pia_quarter_round(working, 3, 4, 9, 14);
    }
    for (index = 0; index < 16; index++) {
        pia_store32_le(out + index * 4, working[index] + state[index]);
    }
}

static void pia_chacha20_apply(const unsigned char key[32],
                               const unsigned char nonce[12],
                               uint32_t counter,
                               const unsigned char *input, size_t len,
                               PiaBuf *output) {
    size_t offset = 0;
    while (offset < len) {
        unsigned char keystream[64];
        unsigned char block[64];
        size_t take = len - offset;
        size_t index = 0;
        if (take > 64) take = 64;
        pia_chacha20_block(key, nonce, counter, keystream);
        for (index = 0; index < take; index++) {
            block[index] =
                (unsigned char)(input[offset + index] ^ keystream[index]);
        }
        pia_buf_add_len(output, (const char *)block, take);
        offset += take;
        counter++;
    }
}

#define PIA_POLY_MASK 0x3ffffffULL

typedef struct {
    uint64_t h[5];
    uint64_t r[5];
    uint64_t s[5];
} PiaPoly1305;

static void pia_poly1305_load_limb(const unsigned char *bytes,
                                   uint64_t limbs[5]) {
    uint32_t t0 = pia_load32_le(bytes);
    uint32_t t1 = pia_load32_le(bytes + 4);
    uint32_t t2 = pia_load32_le(bytes + 8);
    uint32_t t3 = pia_load32_le(bytes + 12);
    limbs[0] = (uint64_t)(t0 & 0x3ffffffU);
    limbs[1] = (uint64_t)(((t0 >> 26) | (t1 << 6)) & 0x3ffffffU);
    limbs[2] = (uint64_t)(((t1 >> 20) | (t2 << 12)) & 0x3ffffffU);
    limbs[3] = (uint64_t)(((t2 >> 14) | (t3 << 18)) & 0x3ffffffU);
    limbs[4] = (uint64_t)((t3 >> 8) & 0x3ffffffU);
}

static void pia_poly1305_init(PiaPoly1305 *ctx, const unsigned char key[32]) {
    uint64_t *r = ctx->r;
    int index = 0;
    for (index = 0; index < 5; index++) {
        ctx->h[index] = 0;
    }
    pia_poly1305_load_limb(key, r);
    /* Clamp r per RFC 8439 section 2.5.2. */
    r[1] &= 0x3ffff03ULL;
    r[2] &= 0x3ffc0ffULL;
    r[3] &= 0x3f03fffULL;
    r[4] &= 0x00fffffULL;
    /* s holds 5*r for the multiplication; s[0] is never used there. The
       second key half (pad) is loaded separately at finalization. */
    ctx->s[0] = 0;
    for (index = 1; index < 5; index++) {
        ctx->s[index] = r[index] * 5ULL;
    }
}

static void pia_poly1305_block(PiaPoly1305 *ctx, const unsigned char block[16],
                               int hibit) {
    uint64_t *h = ctx->h;
    uint64_t *r = ctx->r;
    uint64_t *s = ctx->s;
    uint64_t t[5];
    uint64_t d[5];
    uint64_t carry = 0;
    pia_poly1305_load_limb(block, t);
    h[0] += t[0];
    h[1] += t[1];
    h[2] += t[2];
    h[3] += t[3];
    h[4] += t[4] | (hibit ? (1ULL << 24) : 0ULL);
    d[0] = h[0] * r[0] + h[1] * s[4] + h[2] * s[3] + h[3] * s[2] + h[4] * s[1];
    d[1] = h[0] * r[1] + h[1] * r[0] + h[2] * s[4] + h[3] * s[3] + h[4] * s[2];
    d[2] = h[0] * r[2] + h[1] * r[1] + h[2] * r[0] + h[3] * s[4] + h[4] * s[3];
    d[3] = h[0] * r[3] + h[1] * r[2] + h[2] * r[1] + h[3] * r[0] + h[4] * s[4];
    d[4] = h[0] * r[4] + h[1] * r[3] + h[2] * r[2] + h[3] * r[1] + h[4] * r[0];
    carry = d[0] >> 26;
    h[0] = d[0] & PIA_POLY_MASK;
    d[1] += carry;
    carry = d[1] >> 26;
    h[1] = d[1] & PIA_POLY_MASK;
    d[2] += carry;
    carry = d[2] >> 26;
    h[2] = d[2] & PIA_POLY_MASK;
    d[3] += carry;
    carry = d[3] >> 26;
    h[3] = d[3] & PIA_POLY_MASK;
    d[4] += carry;
    carry = d[4] >> 26;
    h[4] = d[4] & PIA_POLY_MASK;
    h[0] += carry * 5ULL;
    carry = h[0] >> 26;
    h[0] &= PIA_POLY_MASK;
    h[1] += carry;
}

static void pia_poly1305_carry(uint64_t h[5]) {
    uint64_t carry = 0;
    carry = h[1] >> 26;
    h[1] &= PIA_POLY_MASK;
    h[2] += carry;
    carry = h[2] >> 26;
    h[2] &= PIA_POLY_MASK;
    h[3] += carry;
    carry = h[3] >> 26;
    h[3] &= PIA_POLY_MASK;
    h[4] += carry;
    carry = h[4] >> 26;
    h[4] &= PIA_POLY_MASK;
    h[0] += carry * 5ULL;
    carry = h[0] >> 26;
    h[0] &= PIA_POLY_MASK;
    h[1] += carry;
}

static void pia_poly1305_finish(PiaPoly1305 *ctx, const uint64_t pad[5],
                                unsigned char tag[16]) {
    uint64_t prime[5];
    int compare = 0;
    int index = 0;
    pia_poly1305_carry(ctx->h);
    pia_poly1305_carry(ctx->h);
    prime[0] = PIA_POLY_MASK - 4ULL;
    prime[1] = PIA_POLY_MASK;
    prime[2] = PIA_POLY_MASK;
    prime[3] = PIA_POLY_MASK;
    prime[4] = PIA_POLY_MASK;
    for (index = 4; index >= 0; index--) {
        if (ctx->h[index] > prime[index]) {
            compare = 1;
            break;
        }
        if (ctx->h[index] < prime[index]) {
            compare = -1;
            break;
        }
    }
    if (compare >= 0) {
        uint64_t borrow = 0;
        for (index = 0; index < 5; index++) {
            uint64_t subtrahend = prime[index] + borrow;
            borrow = ctx->h[index] < subtrahend ? 1 : 0;
            ctx->h[index] -= subtrahend;
        }
    }
    for (index = 0; index < 5; index++) {
        ctx->h[index] += pad[index];
    }
    pia_poly1305_carry(ctx->h);
    {
        uint64_t bits = 0;
        unsigned int bits_in = 0;
        unsigned int out_index = 0;
        for (index = 0; index < 5 && out_index < 16; index++) {
            bits |= ctx->h[index] << bits_in;
            bits_in += 26;
            while (bits_in >= 8 && out_index < 16) {
                tag[out_index] = (unsigned char)(bits & 0xffULL);
                bits >>= 8;
                bits_in -= 8;
                out_index++;
            }
        }
        while (out_index < 16) {
            tag[out_index] = 0;
            out_index++;
        }
    }
}

static void pia_poly1305_mac(const unsigned char *data, size_t len,
                             const unsigned char key[32],
                             unsigned char tag[16]) {
    PiaPoly1305 ctx;
    uint64_t pad[5];
    pia_poly1305_init(&ctx, key);
    pia_poly1305_load_limb(key + 16, pad);
    while (len >= 16) {
        pia_poly1305_block(&ctx, data, 1);
        data += 16;
        len -= 16;
    }
    if (len > 0) {
        unsigned char block[16];
        memset(block, 0, sizeof(block));
        memcpy(block, data, len);
        block[len] = 1;
        pia_poly1305_block(&ctx, block, 0);
    }
    pia_poly1305_finish(&ctx, pad, tag);

}

static void pia_poly1305_aead_tag(const unsigned char key[32],
                                  const unsigned char nonce[12],
                                  const unsigned char *aad, size_t aad_len,
                                  const unsigned char *ciphertext,
                                  size_t ciphertext_len,
                                  unsigned char tag[16]) {
    unsigned char first_block[64];
    unsigned char poly_key[32];
    PiaBuf mac_data;
    size_t padding = 0;
    size_t index = 0;
    unsigned char lengths[16];
    pia_chacha20_block(key, nonce, 0, first_block);
    memcpy(poly_key, first_block, 32);
    pia_buf_init(&mac_data);
    if (aad_len > 0) pia_buf_add_len(&mac_data, (const char *)aad, aad_len);
    padding = (16 - (aad_len % 16)) % 16;
    for (index = 0; index < padding; index++) pia_buf_char(&mac_data, '\0');
    if (ciphertext_len > 0) {
        pia_buf_add_len(&mac_data, (const char *)ciphertext, ciphertext_len);
    }
    padding = (16 - (ciphertext_len % 16)) % 16;
    for (index = 0; index < padding; index++) pia_buf_char(&mac_data, '\0');
    for (index = 0; index < 8; index++) {
        lengths[index] = (unsigned char)(((uint64_t)aad_len) >> (index * 8));
        lengths[8 + index] =
            (unsigned char)(((uint64_t)ciphertext_len) >> (index * 8));
    }
    pia_buf_add_len(&mac_data, (const char *)lengths, 16);
    pia_poly1305_mac((const unsigned char *)mac_data.data, mac_data.len,
                     poly_key, tag);
    if (mac_data.data != NULL) pia_gc_free(mac_data.data);
}

static int pia_aead_check_key_nonce(PValue key, PValue nonce,
                                    const char *operation) {
    pia_require_str(key, operation);
    pia_require_str(nonce, operation);
    if (key.len != 32) return 0;
    if (nonce.len != 12) return 0;
    return 1;
}

PValue pia_chacha20_poly1305_encrypt(PValue key, PValue nonce,
                                     PValue plaintext, PValue aad) {
    PiaBuf ciphertext;
    unsigned char tag[16];
    if (!pia_aead_check_key_nonce(key, nonce, "chacha20_poly1305_encrypt")) {
        if (key.len != 32) {
            return pia_err_value(pia_str("key must be 32 bytes"));
        }
        return pia_err_value(pia_str("nonce must be 12 bytes"));
    }
    pia_require_str(plaintext, "chacha20_poly1305_encrypt");
    pia_require_str(aad, "chacha20_poly1305_encrypt");
    pia_buf_init(&ciphertext);
    pia_chacha20_apply((const unsigned char *)key.data,
                       (const unsigned char *)nonce.data, 1,
                       (const unsigned char *)plaintext.data, plaintext.len,
                       &ciphertext);
    pia_poly1305_aead_tag((const unsigned char *)key.data,
                          (const unsigned char *)nonce.data,
                          (const unsigned char *)aad.data, aad.len,
                          (const unsigned char *)ciphertext.data,
                          ciphertext.len, tag);
    pia_buf_add_len(&ciphertext, (const char *)tag, 16);
    return pia_ok_value(pia_buf_to_str(&ciphertext));
}

PValue pia_chacha20_poly1305_decrypt(PValue key, PValue nonce,
                                     PValue ciphertext, PValue aad) {
    unsigned char expected[16];
    size_t ciphertext_len = 0;
    unsigned char difference = 0;
    PiaBuf plaintext;
    size_t index = 0;
    if (!pia_aead_check_key_nonce(key, nonce, "chacha20_poly1305_decrypt")) {
        if (key.len != 32) {
            return pia_err_value(pia_str("key must be 32 bytes"));
        }
        return pia_err_value(pia_str("nonce must be 12 bytes"));
    }
    pia_require_str(ciphertext, "chacha20_poly1305_decrypt");
    pia_require_str(aad, "chacha20_poly1305_decrypt");
    if (ciphertext.len < 16) {
        return pia_err_value(pia_str("ciphertext too short"));
    }
    ciphertext_len = ciphertext.len - 16;
    pia_poly1305_aead_tag((const unsigned char *)key.data,
                          (const unsigned char *)nonce.data,
                          (const unsigned char *)aad.data, aad.len,
                          (const unsigned char *)ciphertext.data,
                          ciphertext_len, expected);
    for (index = 0; index < 16; index++) {
        difference = (unsigned char)(
            difference |
            (expected[index] ^ ciphertext.data[ciphertext_len + index]));
    }
    if (difference != 0) {
        return pia_err_value(pia_str("authentication failed"));
    }
    pia_buf_init(&plaintext);
    pia_chacha20_apply((const unsigned char *)key.data,
                       (const unsigned char *)nonce.data, 1,
                       (const unsigned char *)ciphertext.data, ciphertext_len,
                       &plaintext);
    return pia_ok_value(pia_buf_to_str(&plaintext));
}

/* Streaming hashes/AEAD: fixed handle tables of heap contexts.
   SHA-256 contexts wrap the one-shot streaming state directly;
   ChaCha20-Poly1305 streams absorb AAD, then ciphertext, then the
   length block through a re-filtered Poly1305 (see
   pia_poly1305_finish). Decrypt streams release plaintext before
   the tag is checked at finalization — verify the tag before
   trusting streamed plaintext. */
#define PIA_STREAM_MAX_HANDLES 64

static PiaSha256 *pia_sha256_handles[PIA_STREAM_MAX_HANDLES];
static pthread_mutex_t pia_sha256_stream_lock = PTHREAD_MUTEX_INITIALIZER;

PValue pia_sha256_stream_new(void) {
    PiaSha256 *ctx = (PiaSha256 *)pia_xmalloc(sizeof(PiaSha256));
    int handle = -1;
    pia_sha256_init(ctx);
    ctx->refs = 1;
    ctx->dead = 0;
    pthread_mutex_lock(&pia_sha256_stream_lock);
    for (int index = 0; index < PIA_STREAM_MAX_HANDLES; index++) {
        if (pia_sha256_handles[index] == NULL) {
            handle = index;
            pia_sha256_handles[index] = ctx;
            break;
        }
    }
    pthread_mutex_unlock(&pia_sha256_stream_lock);
    if (handle < 0) {
        pia_gc_free(ctx);
        return pia_err_value(pia_str("too many hash contexts"));
    }
    return pia_ok_value(pia_int((long long)handle + 1));
}

static void pia_sha256_stream_release(PiaSha256 *ctx) {
    int do_free = 0;
    pthread_mutex_lock(&pia_sha256_stream_lock);
    ctx->refs--;
    do_free = ctx->dead && ctx->refs <= 0;
    pthread_mutex_unlock(&pia_sha256_stream_lock);
    if (do_free) pia_gc_free(ctx);
}

static PiaSha256 *pia_sha256_stream_lookup(PValue handle_value,
                                           const char *operation) {
    long long handle = 0;
    PiaSha256 *ctx = NULL;
    if (handle_value.tag != P_INT) pia_fail2(operation, "requires int handle");
    handle = handle_value.int_value;
    if (handle < 1 || handle > PIA_STREAM_MAX_HANDLES) return NULL;
    pthread_mutex_lock(&pia_sha256_stream_lock);
    ctx = pia_sha256_handles[handle - 1];
    if (ctx != NULL) ctx->refs++;
    pthread_mutex_unlock(&pia_sha256_stream_lock);
    return ctx;
}

PValue pia_sha256_stream_update(PValue handle_value, PValue data) {
    PiaSha256 *ctx = pia_sha256_stream_lookup(handle_value, "sha256_update");
    if (ctx == NULL) return pia_err_value(pia_str("invalid hash context"));
    pia_require_str(data, "sha256_update");
    pia_sha256_update(ctx, (const unsigned char *)data.data, data.len);
    pia_sha256_stream_release(ctx);
    return pia_ok_value(pia_unit());
}

PValue pia_sha256_stream_final(PValue handle_value) {
    long long handle = 0;
    PiaSha256 *ctx = NULL;
    unsigned char digest[32];
    if (handle_value.tag != P_INT) pia_fail("sha256_final requires int handle");
    handle = handle_value.int_value;
    if (handle < 1 || handle > PIA_STREAM_MAX_HANDLES) {
        return pia_err_value(pia_str("invalid hash context"));
    }
    pthread_mutex_lock(&pia_sha256_stream_lock);
    ctx = pia_sha256_handles[handle - 1];
    pia_sha256_handles[handle - 1] = NULL;
    if (ctx != NULL) ctx->dead = 1;
    pthread_mutex_unlock(&pia_sha256_stream_lock);
    if (ctx == NULL) return pia_err_value(pia_str("invalid hash context"));
    pia_sha256_final(ctx, digest);
    pia_sha256_stream_release(ctx);
    return pia_ok_value(pia_str_len((const char *)digest, 32));
}

typedef struct {
    unsigned char key[32];
    unsigned char nonce[12];
    uint32_t counter;
    unsigned char keystream[64];
    size_t keystream_pos;
    PiaPoly1305 mac;
    uint64_t poly_pad[5];
    unsigned char pending[16];
    size_t pending_len;
    uint64_t aad_len;
    uint64_t ct_len;
    int in_data_phase;
    int decrypt;
    int refs;
    int dead;
} PiaAeadStream;

static PiaAeadStream *pia_aead_handles[PIA_STREAM_MAX_HANDLES];
static pthread_mutex_t pia_aead_stream_lock = PTHREAD_MUTEX_INITIALIZER;

static void pia_polystream_absorb(PiaAeadStream *stream,
                                  const unsigned char *data, size_t len) {
    while (len > 0) {
        size_t take = 16 - stream->pending_len;
        if (take > len) take = len;
        memcpy(stream->pending + stream->pending_len, data, take);
        stream->pending_len += take;
        data += take;
        len -= take;
        if (stream->pending_len == 16) {
            pia_poly1305_block(&stream->mac, stream->pending, 1);
            stream->pending_len = 0;
        }
    }
}

static void pia_polystream_pad16(PiaAeadStream *stream) {
    static const unsigned char zeros[16] = {0};
    if (stream->pending_len != 0)
        pia_polystream_absorb(stream, zeros, 16 - stream->pending_len);
}

static void pia_aead_stream_begin_data(PiaAeadStream *stream) {
    if (!stream->in_data_phase) {
        pia_polystream_pad16(stream);
        stream->in_data_phase = 1;
    }
}

static void pia_aead_stream_finish_tag(PiaAeadStream *stream,
                                       unsigned char tag[16]) {
    unsigned char lengths[16];
    pia_aead_stream_begin_data(stream);
    pia_polystream_pad16(stream);
    for (int index = 0; index < 8; index++) {
        lengths[index] =
            (unsigned char)((stream->aad_len >> (index * 8)) & 0xff);
        lengths[8 + index] =
            (unsigned char)((stream->ct_len >> (index * 8)) & 0xff);
    }
    pia_polystream_absorb(stream, lengths, 16);
    if (stream->pending_len > 0) {
        unsigned char block[16];
        memset(block, 0, sizeof(block));
        memcpy(block, stream->pending, stream->pending_len);
        block[stream->pending_len] = 1;
        pia_poly1305_block(&stream->mac, block, 0);
        stream->pending_len = 0;
    }
    pia_poly1305_finish(&stream->mac, stream->poly_pad, tag);
}

/* Drop one reference; on the last drop of a dead context, wipe
   key material before freeing. Caller holds one reference. */
static void pia_aead_stream_release(PiaAeadStream *stream) {
    int do_free = 0;
    pthread_mutex_lock(&pia_aead_stream_lock);
    stream->refs--;
    do_free = stream->dead && stream->refs <= 0;
    if (do_free) {
        memset(stream->key, 0, sizeof(stream->key));
        memset(stream->nonce, 0, sizeof(stream->nonce));
        memset(stream->keystream, 0, sizeof(stream->keystream));
        memset(stream->pending, 0, sizeof(stream->pending));
        memset(&stream->mac, 0, sizeof(stream->mac));
    }
    pthread_mutex_unlock(&pia_aead_stream_lock);
    if (do_free) pia_gc_free(stream);
}

static PValue pia_aead_stream_new(PValue key, PValue nonce, PValue aad,
                                  int decrypt, const char *operation) {
    PiaAeadStream *stream = NULL;
    unsigned char first_block[64];
    unsigned char poly_key[32];
    int handle = -1;
    if (!pia_aead_check_key_nonce(key, nonce, operation)) {
        return pia_err_value(pia_str("key must be 32 bytes, nonce 12 bytes"));
    }
    pia_require_str(aad, operation);
    stream = (PiaAeadStream *)pia_xmalloc(sizeof(PiaAeadStream));
    memset(stream, 0, sizeof(PiaAeadStream));
    memcpy(stream->key, key.data, 32);
    memcpy(stream->nonce, nonce.data, 12);
    stream->counter = 1;
    stream->keystream_pos = 64;
    stream->aad_len = aad.len;
    stream->decrypt = decrypt;
    pia_chacha20_block(stream->key, stream->nonce, 0, first_block);
    memcpy(poly_key, first_block, 32);
    pia_poly1305_init(&stream->mac, poly_key);
    pia_poly1305_load_limb(poly_key + 16, stream->poly_pad);
    if (aad.len > 0)
        pia_polystream_absorb(stream, (const unsigned char *)aad.data,
                              aad.len);
    stream->refs = 1;
    stream->dead = 0;
    pthread_mutex_lock(&pia_aead_stream_lock);
    for (int index = 0; index < PIA_STREAM_MAX_HANDLES; index++) {
        if (pia_aead_handles[index] == NULL) {
            handle = index;
            pia_aead_handles[index] = stream;
            break;
        }
    }
    pthread_mutex_unlock(&pia_aead_stream_lock);
    if (handle < 0) {
        stream->dead = 1;
        pia_aead_stream_release(stream);
        return pia_err_value(pia_str("too many AEAD contexts"));
    }
    return pia_ok_value(pia_int((long long)handle + 1));
}

PValue pia_aead_enc_new(PValue key, PValue nonce, PValue aad) {
    return pia_aead_stream_new(key, nonce, aad, 0, "aead_enc_new");
}

PValue pia_aead_dec_new(PValue key, PValue nonce, PValue aad) {
    return pia_aead_stream_new(key, nonce, aad, 1, "aead_dec_new");
}

static PiaAeadStream *pia_aead_stream_lookup(PValue handle_value,
                                             const char *operation) {
    long long handle = 0;
    PiaAeadStream *stream = NULL;
    if (handle_value.tag != P_INT) pia_fail2(operation, "requires int handle");
    handle = handle_value.int_value;
    if (handle < 1 || handle > PIA_STREAM_MAX_HANDLES) return NULL;
    pthread_mutex_lock(&pia_aead_stream_lock);
    stream = pia_aead_handles[handle - 1];
    if (stream != NULL) stream->refs++;
    pthread_mutex_unlock(&pia_aead_stream_lock);
    return stream;
}

static PiaAeadStream *pia_aead_stream_take(PValue handle_value,
                                           const char *operation) {
    long long handle = 0;
    PiaAeadStream *stream = NULL;
    if (handle_value.tag != P_INT) pia_fail2(operation, "requires int handle");
    handle = handle_value.int_value;
    if (handle < 1 || handle > PIA_STREAM_MAX_HANDLES) return NULL;
    pthread_mutex_lock(&pia_aead_stream_lock);
    stream = pia_aead_handles[handle - 1];
    pia_aead_handles[handle - 1] = NULL;
    if (stream != NULL) stream->dead = 1;
    pthread_mutex_unlock(&pia_aead_stream_lock);
    return stream;
}

PValue pia_aead_stream_update(PValue handle_value, PValue data) {
    PiaAeadStream *stream =
        pia_aead_stream_lookup(handle_value, "aead_stream_update");
    PiaBuf output;
    size_t offset = 0;
    if (stream == NULL) return pia_err_value(pia_str("invalid AEAD context"));
    pia_require_str(data, "aead_stream_update");
    pia_aead_stream_begin_data(stream);
    pia_buf_init(&output);
    while (offset < (size_t)data.len) {
        unsigned char chunk[64];
        size_t take = 0;
        size_t index = 0;
        if (stream->keystream_pos >= 64) {
            pia_chacha20_block(stream->key, stream->nonce, stream->counter,
                               stream->keystream);
            stream->counter++;
            stream->keystream_pos = 0;
        }
        take = 64 - stream->keystream_pos;
        if (take > (size_t)data.len - offset)
            take = (size_t)data.len - offset;
        for (index = 0; index < take; index++) {
            chunk[index] = (unsigned char)(
                (unsigned char)data.data[offset + index]
                ^ stream->keystream[stream->keystream_pos + index]);
        }
        if (stream->decrypt) {
            pia_polystream_absorb(
                stream, (const unsigned char *)data.data + offset, take);
        } else {
            pia_polystream_absorb(stream, chunk, take);
        }
        pia_buf_add_len(&output, (const char *)chunk, take);
        stream->ct_len += take;
        stream->keystream_pos += take;
        offset += take;
    }
    {
        PValue result = pia_ok_value(pia_buf_to_str(&output));
        pia_aead_stream_release(stream);
        return result;
    }
}

PValue pia_aead_enc_final(PValue handle_value) {
    PiaAeadStream *stream =
        pia_aead_stream_take(handle_value, "aead_enc_final");
    unsigned char tag[16];
    if (stream == NULL) return pia_err_value(pia_str("invalid AEAD context"));
    if (stream->decrypt) {
        pia_aead_stream_release(stream);
        return pia_err_value(pia_str("AEAD context is for decryption"));
    }
    pia_aead_stream_finish_tag(stream, tag);
    pia_aead_stream_release(stream);
    return pia_ok_value(pia_str_len((const char *)tag, 16));
}

PValue pia_aead_dec_final(PValue handle_value, PValue tag_value) {
    PiaAeadStream *stream = NULL;
    unsigned char expected[16];
    unsigned char difference = 0;
    if (tag_value.tag != P_STR) pia_fail("aead_dec_final requires str tag");
    if (tag_value.len != 16) {
        return pia_err_value(pia_str("tag must be 16 bytes"));
    }
    stream = pia_aead_stream_take(handle_value, "aead_dec_final");
    if (stream == NULL) return pia_err_value(pia_str("invalid AEAD context"));
    if (!stream->decrypt) {
        pia_aead_stream_release(stream);
        return pia_err_value(pia_str("AEAD context is for encryption"));
    }
    pia_aead_stream_finish_tag(stream, expected);
    pia_aead_stream_release(stream);
    for (int index = 0; index < 16; index++) {
        difference = (unsigned char)(
            difference
            | (expected[index] ^ (unsigned char)tag_value.data[index]));
    }
    if (difference != 0) {
        return pia_err_value(pia_str("authentication failed"));
    }
    return pia_ok_value(pia_unit());
}

/* Ed25519 / X25519 via libcrypto EVP, loaded lazily with dlopen so
   generated programs do not gain a link-time OpenSSL dependency:
   without libcrypto.so the primitives return Err (sign/derive) or
   false (verify). Algorithm IDs are the stable NIDs from
   obj_mac.h (NID_ED25519=1087, NID_X25519=1034); every other type
   is an opaque pointer to avoid depending on OpenSSL headers. */
#if defined(__linux__)
typedef void *PiaEvpPkey;
typedef void *PiaEvpCtx;
typedef PiaEvpPkey *(*PiaFnNewRaw)(int, void *, const unsigned char *, size_t);
typedef int (*PiaFnGetRawPublic)(const PiaEvpPkey *, unsigned char *, size_t *);
typedef PiaEvpCtx *(*PiaFnCtxNew)(void);
typedef void (*PiaFnCtxFree)(PiaEvpCtx *);
typedef int (*PiaFnDigestInit)(PiaEvpCtx *, void **, const void *, void *,
                               PiaEvpPkey *);
typedef int (*PiaFnDigestUpdate)(PiaEvpCtx *, const void *, size_t);
typedef int (*PiaFnDigestFinal)(PiaEvpCtx *, unsigned char *, size_t *);
typedef int (*PiaFnDigestVerifyFinal)(PiaEvpCtx *, const unsigned char *,
                                       size_t);
typedef int (*PiaFnDigestSign)(PiaEvpCtx *, unsigned char *, size_t *,
                                const unsigned char *, size_t);
typedef int (*PiaFnDigestVerify)(PiaEvpCtx *, const unsigned char *, size_t,
                                  const unsigned char *, size_t);
typedef void (*PiaFnPkeyFree)(PiaEvpPkey *);
typedef PiaEvpCtx *(*PiaFnPkeyCtxNew)(PiaEvpPkey *, void *);
typedef int (*PiaFnDeriveInit)(PiaEvpCtx *);
typedef int (*PiaFnDeriveSetPeer)(PiaEvpCtx *, PiaEvpPkey *);
typedef int (*PiaFnDerive)(PiaEvpCtx *, unsigned char *, size_t *);

typedef struct {
    int available;
    PiaFnNewRaw new_private;
    PiaFnNewRaw new_public;
    PiaFnGetRawPublic get_public;
    PiaFnCtxNew ctx_new;
    PiaFnCtxFree ctx_free;
    PiaFnDigestInit sign_init;
    PiaFnDigestInit verify_init;
    PiaFnDigestSign sign_oneshot;
    PiaFnDigestVerify verify_oneshot;
    PiaFnPkeyFree pkey_free;
    PiaFnPkeyCtxNew pkey_ctx_new;
    PiaFnDeriveInit derive_init;
    PiaFnDeriveSetPeer derive_set_peer;
    PiaFnDerive derive;
} PiaCryptoDl;

static PiaCryptoDl pia_crypto_dl;
static pthread_once_t pia_crypto_once = PTHREAD_ONCE_INIT;

#define PIA_CRYPTO_LOAD(field, name)                                       \
    do {                                                                   \
        void *pia_sym = dlsym(pia_crypto_handle, name);                    \
        if (pia_sym != NULL)                                               \
            memcpy(&pia_crypto_dl.field, &pia_sym, sizeof(pia_sym));       \
    } while (0)

static void pia_crypto_load_once(void) {
    void *pia_crypto_handle = pia_dlopen_fallback("libcrypto.so.3", "libcrypto.so");
    if (pia_crypto_handle == NULL) return;
    PIA_CRYPTO_LOAD(new_private, "EVP_PKEY_new_raw_private_key");
    PIA_CRYPTO_LOAD(new_public, "EVP_PKEY_new_raw_public_key");
    PIA_CRYPTO_LOAD(get_public, "EVP_PKEY_get_raw_public_key");
    PIA_CRYPTO_LOAD(ctx_new, "EVP_MD_CTX_new");
    PIA_CRYPTO_LOAD(ctx_free, "EVP_MD_CTX_free");
    PIA_CRYPTO_LOAD(sign_init, "EVP_DigestSignInit");
    PIA_CRYPTO_LOAD(verify_init, "EVP_DigestVerifyInit");
    PIA_CRYPTO_LOAD(sign_oneshot, "EVP_DigestSign");
    PIA_CRYPTO_LOAD(verify_oneshot, "EVP_DigestVerify");
    PIA_CRYPTO_LOAD(pkey_free, "EVP_PKEY_free");
    PIA_CRYPTO_LOAD(pkey_ctx_new, "EVP_PKEY_CTX_new");
    PIA_CRYPTO_LOAD(derive_init, "EVP_PKEY_derive_init");
    PIA_CRYPTO_LOAD(derive_set_peer, "EVP_PKEY_derive_set_peer");
    PIA_CRYPTO_LOAD(derive, "EVP_PKEY_derive");
    pia_crypto_dl.available =
        pia_crypto_dl.new_private != NULL
        && pia_crypto_dl.new_public != NULL
        && pia_crypto_dl.get_public != NULL
        && pia_crypto_dl.ctx_new != NULL
        && pia_crypto_dl.ctx_free != NULL
        && pia_crypto_dl.sign_init != NULL
        && pia_crypto_dl.verify_init != NULL
        && pia_crypto_dl.sign_oneshot != NULL
        && pia_crypto_dl.verify_oneshot != NULL
        && pia_crypto_dl.pkey_free != NULL
        && pia_crypto_dl.pkey_ctx_new != NULL
        && pia_crypto_dl.derive_init != NULL
        && pia_crypto_dl.derive_set_peer != NULL
        && pia_crypto_dl.derive != NULL;
}

#undef PIA_CRYPTO_LOAD

static int pia_crypto_available(void) {
    pthread_once(&pia_crypto_once, pia_crypto_load_once);
    return pia_crypto_dl.available;
}

static PValue pia_crypto_unavailable(void) {
    return pia_err_value(pia_str("crypto library unavailable (libcrypto)"));
}

#define PIA_NID_X25519 1034
#define PIA_NID_ED25519 1087

typedef int (*PiaFnPwhash)(unsigned char *, unsigned long long,
                               const char *, unsigned long long,
                               const unsigned char *, unsigned long long,
                               size_t, int);

static PiaFnPwhash pia_sodium_pwhash = NULL;
static pthread_once_t pia_sodium_once = PTHREAD_ONCE_INIT;

static void pia_sodium_load_once(void) {
    void *handle = pia_dlopen_fallback("libsodium.so.23", "libsodium.so");
    if (handle != NULL) {
        void *pia_sym = dlsym(handle, "crypto_pwhash");
        if (pia_sym != NULL)
            memcpy(&pia_sodium_pwhash, &pia_sym, sizeof(pia_sym));
    }
}

static int pia_sodium_available(void) {
    pthread_once(&pia_sodium_once, pia_sodium_load_once);
    return pia_sodium_pwhash != NULL;
}

PValue pia_argon2id(PValue password, PValue salt, PValue out_len_value,
                    PValue ops_value, PValue mem_value) {
    unsigned char *derived = NULL;
    int ok = 0;
    if (!pia_sodium_available()) {
        return pia_err_value(pia_str("crypto library unavailable (libsodium)"));
    }
    pia_require_str(password, "argon2id");
    pia_require_str(salt, "argon2id");
    if (salt.len != 16) {
        return pia_err_value(pia_str("argon2id salt must be 16 bytes"));
    }
    if (out_len_value.tag != P_INT || ops_value.tag != P_INT
        || mem_value.tag != P_INT) {
        pia_fail("argon2id requires int length and limits");
    }
    if (out_len_value.int_value <= 0 || out_len_value.int_value > (long long)PIA_MAX_RANDOM_BYTES
        || ops_value.int_value <= 0 || ops_value.int_value > 100000
        || mem_value.int_value <= 0 || mem_value.int_value > 4294967296LL) {
        return pia_err_value(pia_str("invalid argon2id parameters"));
    }
    derived = (unsigned char *)pia_xmalloc((size_t)out_len_value.int_value);
    /* crypto_pwhash_ALG_ARGON2ID13 = 2 */
    ok = pia_sodium_pwhash(
             derived, (unsigned long long)out_len_value.int_value,
             password.data, (unsigned long long)password.len,
             (const unsigned char *)salt.data,
             (unsigned long long)ops_value.int_value,
             (size_t)mem_value.int_value, 2)
         == 0;
    if (!ok) {
        memset(derived, 0, (size_t)out_len_value.int_value);
        pia_gc_free(derived);
        return pia_err_value(pia_str("argon2id derivation failed"));
    }
    {
        PValue result = pia_str_len((const char *)derived,
                                    (size_t)out_len_value.int_value);
        memset(derived, 0, (size_t)out_len_value.int_value);
        pia_gc_free(derived);
        return pia_ok_value(result);
    }
}


static PValue pia_err_concat(const char *prefix, const char *suffix) {
    PiaBuf buffer;
    pia_buf_init(&buffer);
    pia_buf_add(&buffer, prefix);
    pia_buf_add(&buffer, suffix);
    return pia_err_value(pia_buf_to_str(&buffer));
}

/* Shared raw-public-key derivation for Ed25519/X25519 (identical
   bodies except NID and diagnostic strings). */
static PValue pia_evp_raw_public(PValue secret, int nid,
                                 const char *operation, const char *display) {
    PiaEvpPkey pkey = NULL;
    unsigned char pub[32];
    size_t pub_len = sizeof(pub);
    if (!pia_crypto_available()) return pia_crypto_unavailable();
    pia_require_str(secret, operation);
    if (secret.len != 32)
        return pia_err_concat(display, " secret key must be 32 bytes");
    pkey = pia_crypto_dl.new_private(
        nid, NULL, (const unsigned char *)secret.data, 32);
    if (pkey == NULL) return pia_err_concat(display, " key rejected");
    if (pia_crypto_dl.get_public(pkey, pub, &pub_len) != 1 || pub_len != 32) {
        pia_crypto_dl.pkey_free(pkey);
        return pia_err_concat(display, " public key derivation failed");
    }
    pia_crypto_dl.pkey_free(pkey);
    return pia_ok_value(pia_str_len((const char *)pub, 32));
}

PValue pia_ed25519_public(PValue secret) {
    return pia_evp_raw_public(secret, PIA_NID_ED25519, "ed25519_public", "ed25519");
}

PValue pia_ed25519_sign(PValue secret, PValue message) {
    PiaEvpPkey pkey = NULL;
    PiaEvpCtx *ctx = NULL;
    unsigned char signature[64];
    size_t signature_len = sizeof(signature);
    int ok = 0;
    if (!pia_crypto_available()) return pia_crypto_unavailable();
    pia_require_str(secret, "ed25519_sign");
    pia_require_str(message, "ed25519_sign");
    if (secret.len != 32) {
        return pia_err_value(pia_str("ed25519 secret key must be 32 bytes"));
    }
    pkey = pia_crypto_dl.new_private(
        PIA_NID_ED25519, NULL, (const unsigned char *)secret.data, 32);
    if (pkey == NULL) return pia_err_value(pia_str("ed25519 key rejected"));
    ctx = pia_crypto_dl.ctx_new();
    if (ctx != NULL
        && pia_crypto_dl.sign_init(ctx, NULL, NULL, NULL, pkey) == 1
        && pia_crypto_dl.sign_oneshot(
               ctx, signature, &signature_len,
               (const unsigned char *)message.data, message.len)
               == 1
        && signature_len == 64) {
        ok = 1;
    }
    if (ctx != NULL) pia_crypto_dl.ctx_free(ctx);
    pia_crypto_dl.pkey_free(pkey);
    if (!ok) return pia_err_value(pia_str("ed25519 signing failed"));
    return pia_ok_value(pia_str_len((const char *)signature, 64));
}

PValue pia_ed25519_verify(PValue public_key, PValue message,
                          PValue signature) {
    PiaEvpPkey pkey = NULL;
    PiaEvpCtx *ctx = NULL;
    int verified = 0;
    if (!pia_crypto_available()) return pia_bool(0);
    pia_require_str(public_key, "ed25519_verify");
    pia_require_str(message, "ed25519_verify");
    pia_require_str(signature, "ed25519_verify");
    if (public_key.len != 32 || signature.len != 64) return pia_bool(0);
    pkey = pia_crypto_dl.new_public(
        PIA_NID_ED25519, NULL, (const unsigned char *)public_key.data, 32);
    if (pkey == NULL) return pia_bool(0);
    ctx = pia_crypto_dl.ctx_new();
    if (ctx != NULL
        && pia_crypto_dl.verify_init(ctx, NULL, NULL, NULL, pkey) == 1
        && pia_crypto_dl.verify_oneshot(
               ctx, (const unsigned char *)signature.data, 64,
               (const unsigned char *)message.data, message.len)
               == 1) {
        verified = 1;
    }
    if (ctx != NULL) pia_crypto_dl.ctx_free(ctx);
    pia_crypto_dl.pkey_free(pkey);
    return pia_bool(verified);
}

PValue pia_x25519_public(PValue secret) {
    return pia_evp_raw_public(secret, PIA_NID_X25519, "x25519_public", "x25519");
}

PValue pia_x25519_shared(PValue secret, PValue peer_public) {
    PiaEvpPkey priv = NULL;
    PiaEvpPkey peer = NULL;
    PiaEvpCtx *ctx = NULL;
    unsigned char shared[32];
    size_t shared_len = sizeof(shared);
    int ok = 0;
    if (!pia_crypto_available()) return pia_crypto_unavailable();
    pia_require_str(secret, "x25519_shared");
    pia_require_str(peer_public, "x25519_shared");
    if (secret.len != 32 || peer_public.len != 32) {
        return pia_err_value(pia_str("x25519 keys must be 32 bytes"));
    }
    priv = pia_crypto_dl.new_private(
        PIA_NID_X25519, NULL, (const unsigned char *)secret.data, 32);
    peer = pia_crypto_dl.new_public(
        PIA_NID_X25519, NULL, (const unsigned char *)peer_public.data, 32);
    if (priv != NULL && peer != NULL) {
        ctx = pia_crypto_dl.pkey_ctx_new(priv, NULL);
        if (ctx != NULL
            && pia_crypto_dl.derive_init(ctx) == 1
            && pia_crypto_dl.derive_set_peer(ctx, peer) == 1
            && pia_crypto_dl.derive(ctx, shared, &shared_len) == 1
            && shared_len == 32) {
            ok = 1;
        }
    }
    if (ctx != NULL) pia_crypto_dl.ctx_free(ctx);
    if (peer != NULL) pia_crypto_dl.pkey_free(peer);
    if (priv != NULL) pia_crypto_dl.pkey_free(priv);
    if (!ok) return pia_err_value(pia_str("x25519 agreement failed"));
    return pia_ok_value(pia_str_len((const char *)shared, 32));
}
#else
PValue pia_argon2id(PValue password, PValue salt, PValue out_len,
                    PValue opslimit, PValue memlimit) {
    (void)password;
    (void)salt;
    (void)out_len;
    (void)opslimit;
    (void)memlimit;
    return pia_err_value(pia_str("crypto library unavailable (libsodium)"));
}
PValue pia_ed25519_public(PValue secret) {
    (void)secret;
    return pia_err_value(pia_str("crypto library unavailable (libcrypto)"));
}
PValue pia_ed25519_sign(PValue secret, PValue message) {
    (void)secret;
    (void)message;
    return pia_err_value(pia_str("crypto library unavailable (libcrypto)"));
}
PValue pia_ed25519_verify(PValue public_key, PValue message, PValue signature) {
    (void)public_key;
    (void)message;
    (void)signature;
    return pia_bool(0);
}
PValue pia_x25519_public(PValue secret) {
    (void)secret;
    return pia_err_value(pia_str("crypto library unavailable (libcrypto)"));
}
PValue pia_x25519_shared(PValue secret, PValue peer_public) {
    (void)secret;
    (void)peer_public;
    return pia_err_value(pia_str("crypto library unavailable (libcrypto)"));
}
#endif


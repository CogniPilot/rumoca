// Called for nonvolatile, nonoverlapping LLVM memcpy intrinsics in generic address space.
// Some generated FMI arrays carry byte alignment in IR but are aligned at runtime.
#include <stdint.h>
#include <stddef.h>

typedef uint64_t Word __attribute__((may_alias));
typedef uint32_t Word32 __attribute__((may_alias));
typedef uint64_t Pair __attribute__((vector_size(16), may_alias));

#ifdef RMC_CUDA_BLOCK_COPIES
int rmc_block_copy(unsigned char *, const unsigned char *, size_t);
#endif

/* Both pointers are word-aligned. Align the destination for paired stores.
   A source at the opposite alignment still supplies two word loads per pair. */
static inline void copy_words(unsigned char *restrict destination, const unsigned char *restrict source, size_t count) {
    if (count < 8) {
        while (count--) *destination++ = *source++;
        return;
    }
    if ((uintptr_t)destination & 8) {
        *(Word *)destination = *(const Word *)source;
        destination += 8;
        source += 8;
        count -= 8;
    }
    Pair *to = (Pair *)destination;
    if (((uintptr_t)source & 15) == 0) {
        const Pair *from = (const Pair *)source;
        /* Issue every load of a 128-byte block before its stores, so one
           memory latency covers eight transfers. */
        while (count >= 128) {
            Pair block[8];
            for (size_t i = 0; i < 8; ++i) block[i] = from[i];
            for (size_t i = 0; i < 8; ++i) to[i] = block[i];
            from += 8;
            to += 8;
            count -= 128;
        }
        while (count >= 64) {
            for (size_t i = 0; i < 4; ++i) to[i] = from[i];
            from += 4;
            to += 4;
            count -= 64;
        }
        source = (const unsigned char *)from;
    } else {
        const Word *from = (const Word *)source;
        while (count >= 128) {
            Word block[16];
            for (size_t i = 0; i < 16; ++i) block[i] = from[i];
            for (size_t i = 0; i < 8; ++i) {
                Pair pair = {block[2 * i], block[2 * i + 1]};
                to[i] = pair;
            }
            from += 16;
            to += 8;
            count -= 128;
        }
        while (count >= 64) {
            for (size_t i = 0; i < 4; ++i) {
                Pair pair = {from[2 * i], from[2 * i + 1]};
                to[i] = pair;
            }
            from += 8;
            to += 4;
            count -= 64;
        }
        source = (const unsigned char *)from;
    }
    destination = (unsigned char *)to;
    while (count >= 8) {
        *(Word *)destination = *(const Word *)source;
        destination += 8;
        source += 8;
        count -= 8;
    }
    while (count--) *destination++ = *source++;
}

#ifdef RMC_SPMD_LANES
/* Set while one lane runs a distributed map pass: its copies stay serial. */
#ifndef RMC_SPMD_BLOCK
#define RMC_SPMD_BLOCK 32
#endif
/* One flag per world group of the block. */
__attribute__((address_space(3))) volatile unsigned rmc_spmd_inside[RMC_SPMD_BLOCK / RMC_SPMD_LANES];
/* World-shared storage: global memory, or the world's tile in the block's
   shared memory (SOLVE-C153). */
static inline int rmc_spmd_global(const void *pointer) {
    int result;
    __asm__ ("{ .reg .pred p, q; isspacep.global p, %1; isspacep.shared q, %1; or.pred p, p, q; selp.u32 %0,1,0,p; }"
             : "=r"(result) : "l"(pointer));
    return result;
}
#endif
#ifdef RMC_COPY_SITES
__attribute__((always_inline))
#endif
void rmc_cuda_copy(unsigned char *destination, const unsigned char *source, size_t count) {
    if (destination == source) return;
#ifdef RMC_SPMD_LANES
    /* EXPERIMENT (SPMD): the world's lanes split a copy between global
       buffers word by word, then meet at a warp barrier. */
    if (!rmc_spmd_inside[__nvvm_read_ptx_sreg_tid_x() / RMC_SPMD_LANES] && ((((uintptr_t)destination | (uintptr_t)source | count) & 7) == 0) &&
        rmc_spmd_global(destination) && rmc_spmd_global(source)) {
        const unsigned rank = __nvvm_read_ptx_sreg_tid_x() % RMC_SPMD_LANES;
        const unsigned group = RMC_SPMD_LANES >= 32 ? 0xffffffffu
            : ((1u << RMC_SPMD_LANES) - 1u) << (__nvvm_read_ptx_sreg_tid_x() % 32 / RMC_SPMD_LANES * RMC_SPMD_LANES);
        const size_t words = count / 8;
        __asm__ volatile("bar.warp.sync %0;" :: "r"(group) : "memory");
        for (size_t w = rank; w < words; w += RMC_SPMD_LANES)
            ((Word *)destination)[w] = ((const Word *)source)[w];
        __asm__ volatile("bar.warp.sync %0;" :: "r"(group) : "memory");
        return;
    }
#endif
#ifdef RMC_CUDA_BLOCK_COPIES
    if (rmc_block_copy(destination, source, count)) return;
#endif
    uintptr_t addresses = (uintptr_t)destination | (uintptr_t)source;
    if ((addresses & 7) == 0) {
        copy_words(destination, source, count);
        return;
    }
    if ((addresses & 3) == 0) {
        while (count >= 4) {
            *(Word32 *)destination = *(const Word32 *)source;
            destination += 4;
            source += 4;
            count -= 4;
        }
    }
    while (count--) *destination++ = *source++;
}

/* Called for nonvolatile LLVM memset intrinsics of at least 96 bytes. NVPTX
   lowers a memset above 128 bytes to a byte loop whatever its alignment; the
   generated zero fills of Real arrays are word-aligned at runtime. */
#ifdef RMC_COPY_SITES
__attribute__((always_inline))
#endif
void rmc_cuda_fill(unsigned char *destination, unsigned char value, size_t count) {
    const uint32_t byte = value;
    const uint32_t word = byte | byte << 8 | byte << 16 | byte << 24;
#ifdef RMC_SPMD_LANES
    /* EXPERIMENT (SPMD): the world's lanes split a fill of world-shared
       storage word by word, then meet at a warp barrier, as copies do. */
    if (!rmc_spmd_inside[__nvvm_read_ptx_sreg_tid_x() / RMC_SPMD_LANES] && ((((uintptr_t)destination | count) & 7) == 0) &&
        rmc_spmd_global(destination)) {
        const unsigned rank = __nvvm_read_ptx_sreg_tid_x() % RMC_SPMD_LANES;
        const unsigned group = RMC_SPMD_LANES >= 32 ? 0xffffffffu
            : ((1u << RMC_SPMD_LANES) - 1u) << (__nvvm_read_ptx_sreg_tid_x() % 32 / RMC_SPMD_LANES * RMC_SPMD_LANES);
        const Word pair = (Word)word << 32 | word;
        __asm__ volatile("bar.warp.sync %0;" :: "r"(group) : "memory");
        for (size_t w = rank; w < count / 8; w += RMC_SPMD_LANES) ((Word *)destination)[w] = pair;
        __asm__ volatile("bar.warp.sync %0;" :: "r"(group) : "memory");
        return;
    }
#endif
    if (((uintptr_t)destination & 7) == 0) {
        const Word pair = (Word)word << 32 | word;
        for (; count >= 8; count -= 8, destination += 8) *(Word *)destination = pair;
    }
    if (((uintptr_t)destination & 3) == 0) {
        for (; count >= 4; count -= 4, destination += 4) *(Word32 *)destination = word;
    }
    while (count--) *destination++ = value;
}

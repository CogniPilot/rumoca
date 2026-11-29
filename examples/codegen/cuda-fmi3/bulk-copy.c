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
        while (count >= 64) {
            for (size_t i = 0; i < 4; ++i) to[i] = from[i];
            from += 4;
            to += 4;
            count -= 64;
        }
        source = (const unsigned char *)from;
    } else {
        const Word *from = (const Word *)source;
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

void rmc_cuda_copy(unsigned char *destination, const unsigned char *source, size_t count) {
    if (destination == source) return;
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

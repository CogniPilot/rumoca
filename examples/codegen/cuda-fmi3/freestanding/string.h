#include <stddef.h>
#include <stdint.h>
size_t strlen(const char*);
int strcmp(const char*,const char*);
char*strchr(const char*,int);
int memcmp(const void*,const void*,size_t);
#define memcpy __builtin_memcpy
#define memmove __builtin_memmove
#define memset __builtin_memset

/* Generated FMI code compares Float64 values bitwise. Freestanding builds
   keep memcmp a call, so fold aligned whole words in place. memcmp promises
   only the sign: the first differing word decides it in byte order (its
   byte-swapped value on this little-endian target), and returning a
   constant -1 or 1 lets `memcmp(...) != 0` fold to the word compare. */
typedef uint64_t rmc_memcmp_word __attribute__((may_alias));
static inline int rmc_memcmp_inline(const void* left, const void* right, size_t size) {
    if (size % sizeof(rmc_memcmp_word) == 0 && (((uintptr_t)left | (uintptr_t)right) & (sizeof(rmc_memcmp_word) - 1)) == 0) {
        const rmc_memcmp_word* a = (const rmc_memcmp_word*)left;
        const rmc_memcmp_word* b = (const rmc_memcmp_word*)right;
        for (size_t k = 0; k < size / sizeof(rmc_memcmp_word); ++k)
            if (a[k] != b[k]) return __builtin_bswap64(a[k]) < __builtin_bswap64(b[k]) ? -1 : 1;
        return 0;
    }
    return (memcmp)(left, right, size);
}
#define memcmp(left, right, size) rmc_memcmp_inline((left), (right), (size))

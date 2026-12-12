/* Forged serialized FMU states against the shared FMI 3 state decoder, built
 * natively with AddressSanitizer. Each forged image is re-signed, so it passes
 * the checksum and reaches the decoder, and is held in an allocation of exactly
 * its size, so any read past its end is a sanitizer report, not a silent read.
 *
 *   driver <instantiation token> <String value reference>
 *
 * Prints "OK forged states refused" when every forgery is refused with
 * fmi3Error and an unforged image round-trips; exits non-zero otherwise. */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "fmi3Functions.h"

static const char marker[] = "forged-text-marker";

static void logger(fmi3InstanceEnvironment environment, fmi3Status status, fmi3String category, fmi3String message) {
    (void)environment;
    (void)status;
    (void)category;
    (void)message;
}

static uint64_t fnv1a(const fmi3Byte* bytes, size_t size) {
    uint64_t hash = UINT64_C(14695981039346656037);
    for (size_t at = 0; at < size; ++at) hash = (hash ^ bytes[at]) * UINT64_C(1099511628211);
    return hash;
}

static void write_word(fmi3Byte* at, uint64_t value) {
    for (int byte = 0; byte < 8; ++byte) {
        at[byte] = (fmi3Byte)value;
        value >>= 8u;
    }
}

/* The checksum is the image's last eight bytes: FNV-1a of everything before them. */
static void resign(fmi3Byte* image, size_t size) {
    write_word(image + size - 8, fnv1a(image, size - 8));
}

/* An exact-size copy of the first `size` bytes of `image`, re-signed. */
static fmi3Byte* exact_copy(const fmi3Byte* image, size_t copied, size_t size) {
    fmi3Byte* copy = malloc(size);
    if (!copy) exit(3);
    memcpy(copy, image, copied < size ? copied : size);
    return copy;
}

static int failures = 0;

static void expect_refused(fmi3Instance instance, const char* what, fmi3Byte* image, size_t size) {
    resign(image, size);
    fmi3FMUState state = NULL;
    fmi3Status status = fmi3DeserializeFMUState(instance, image, size, &state);
    if (status != fmi3Error || state != NULL) {
        fprintf(stderr, "FAIL %s: status %d, state %p\n", what, (int)status, (void*)state);
        ++failures;
        if (state) fmi3FreeFMUState(instance, &state);
    }
    free(image);
}

int main(int argc, char** argv) {
    if (argc != 3) {
        fprintf(stderr, "usage: driver TOKEN STRING_VR\n");
        return 2;
    }
    const fmi3ValueReference text = (fmi3ValueReference)strtoul(argv[2], NULL, 10);
    fmi3Instance instance = fmi3InstantiateCoSimulation("asan", argv[1], NULL, fmi3False, fmi3False, fmi3False,
        fmi3False, NULL, 0, NULL, logger, NULL);
    if (!instance) {
        fprintf(stderr, "FAIL instantiate\n");
        return 1;
    }
    const fmi3String value = marker;
    if (fmi3EnterInitializationMode(instance, fmi3False, 0.0, 0.0, fmi3True, 1.0) != fmi3OK
        || fmi3SetString(instance, &text, 1, &value, 1) != fmi3OK
        || fmi3ExitInitializationMode(instance) != fmi3OK) {
        fprintf(stderr, "FAIL initialize\n");
        return 1;
    }
    fmi3FMUState state = NULL;
    size_t size = 0;
    if (fmi3GetFMUState(instance, &state) != fmi3OK || fmi3SerializedFMUStateSize(instance, state, &size) != fmi3OK) {
        fprintf(stderr, "FAIL serialize size\n");
        return 1;
    }
    fmi3Byte* image = malloc(size);
    if (!image || fmi3SerializeFMUState(instance, state, image, size) != fmi3OK) {
        fprintf(stderr, "FAIL serialize\n");
        return 1;
    }
    fmi3FreeFMUState(instance, &state);

    /* The marker text, and its length word right before it. */
    const size_t marker_length = sizeof(marker) - 1;
    size_t found = SIZE_MAX;
    for (size_t at = 8; at + marker_length <= size - 8; ++at) {
        if (memcmp(image + at, marker, marker_length) == 0) {
            found = at;
            break;
        }
    }
    if (found == SIZE_MAX) {
        fprintf(stderr, "FAIL the serialized state does not hold the String value\n");
        return 1;
    }
    const size_t length_word = found - 8;

    /* An unforged exact-size image round-trips. */
    {
        fmi3Byte* copy = exact_copy(image, size, size);
        fmi3FMUState decoded = NULL;
        if (fmi3DeserializeFMUState(instance, copy, size, &decoded) != fmi3OK || !decoded) {
            fprintf(stderr, "FAIL the unforged image does not decode\n");
            ++failures;
        } else {
            fmi3FreeFMUState(instance, &decoded);
        }
        free(copy);
    }
    /* (a) The last text's length made to run past the end of the image. Only
     * the checksum follows that text, and the forged length is chosen so the
     * checksum holds no zero byte: a decoder that scanned the claimed length
     * would find no NUL in the image and read past its end. */
    {
        size_t last = SIZE_MAX;
        for (size_t at = 8; at + 8 <= size - 8; ++at) {
            uint64_t length = 0;
            for (int byte = 0; byte < 8; ++byte) length |= (uint64_t)image[at + byte] << (8u * byte);
            if (length > 0 && length == size - 8 - (at + 8) && !memchr(image + at + 8, 0, (size_t)length)) last = at;
        }
        if (last == SIZE_MAX) {
            fprintf(stderr, "FAIL no text ends at the checksum\n");
            return 1;
        }
        fmi3Byte* copy = exact_copy(image, size, size);
        for (uint64_t extra = 64;; ++extra) {
            write_word(copy + last, (uint64_t)(size - 8 - (last + 8)) + extra);
            resign(copy, size);
            if (!memchr(copy + size - 8, 0, 8)) break;
        }
        expect_refused(instance, "text length past the end", copy, size);
    }
    /* (b) One extra byte between the last text and the checksum. */
    {
        fmi3Byte* copy = exact_copy(image, size - 8, size + 1);
        copy[size - 8] = 0x5a;
        expect_refused(instance, "extra trailing byte", copy, size + 1);
    }
    /* (c) A NUL inside a text. */
    {
        fmi3Byte* copy = exact_copy(image, size, size);
        copy[found + marker_length / 2] = 0;
        expect_refused(instance, "NUL inside a text", copy, size);
    }
    /* (d) The image cut off inside the marker's length word, so no length word fits.
     * A read past the end here stays inside the checksum, so this guard is
     * checked by the refusal, not by the sanitizer. */
    {
        const size_t cut = length_word + 3;
        fmi3Byte* copy = exact_copy(image, cut, cut + 8);
        expect_refused(instance, "text length word cut off", copy, cut + 8);
    }
    free(image);
    fmi3FreeInstance(instance);
    if (failures) return 1;
    printf("OK forged states refused\n");
    return 0;
}

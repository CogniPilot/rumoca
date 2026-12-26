/* SPDX-License-Identifier: Apache-2.0 */
#ifndef RUMOCA_BYTES_H
#define RUMOCA_BYTES_H
#include "ModelicaUtilities.h"
#include <limits.h>
#include <stdio.h>

static int rumoca_bytes_size(const char *path) {
    FILE *file = fopen(path, "rb");
    if (!file) ModelicaFormatError("Cannot open binary file: %s", path);
    long size = fseek(file, 0, SEEK_END) ? -1 : ftell(file);
    fclose(file);
    if (size < 0 || size > INT_MAX)
        ModelicaFormatError("File size outside Modelica Integer range: %s", path);
    return (int)size;
}

static void rumoca_bytes_read(const char *path, int offset, int length, int *out) {
    FILE *file = fopen(path, "rb");
    if (!file) ModelicaFormatError("Cannot open binary file: %s", path);
    unsigned char chunk[8192];
    long size = fseek(file, 0, SEEK_END) ? -1 : ftell(file);
    int ok = offset >= 0 && length >= 0 && size >= offset && length <= size - offset
        && fseek(file, offset, SEEK_SET) == 0;
    for (int pos = 0; ok && pos < length;) {
        size_t n = (size_t)(length - pos);
        if (n > sizeof(chunk)) n = sizeof(chunk);
        ok = fread(chunk, 1, n, file) == n;
        if (ok) for (size_t i = 0; i < n; ++i) out[pos++] = chunk[i];
    }
    fclose(file);
    if (!ok) ModelicaFormatError("Cannot read %d bytes at offset %d in %s", length, offset, path);
}

static int rumoca_bytes_write(const char *path, const int *bytes, size_t length) {
    for (size_t i = 0; i < length; ++i)
        if (bytes[i] < 0 || bytes[i] > 255)
            ModelicaFormatError("Invalid octet at position %zu in %s", i + 1, path);
    FILE *file = fopen(path, "wb");
    if (!file) ModelicaFormatError("Cannot create binary file: %s", path);
    unsigned char chunk[8192];
    size_t pos = 0;
    while (pos < length) {
        size_t n = length - pos;
        if (n > sizeof(chunk)) n = sizeof(chunk);
        for (size_t i = 0; i < n; ++i) chunk[i] = (unsigned char)bytes[pos++];
        if (fwrite(chunk, 1, n, file) != n) {
            fclose(file);
            ModelicaFormatError("Cannot write binary file: %s", path);
        }
    }
    if (fclose(file)) ModelicaFormatError("Cannot close binary file: %s", path);
    return 1;
}
#endif

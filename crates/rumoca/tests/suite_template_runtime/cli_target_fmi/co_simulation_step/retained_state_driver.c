#include "sources/model.h"
#include <assert.h>

enum { FIRST_TICK = 2, LAST_TICK = 8, OUTPUT_COUNT = 4 };
static const double interval = 0.125;
static const fmi3ValueReference command = @COMMAND@;
static const fmi3ValueReference outputs[OUTPUT_COUNT] = {@X@, @HELD@, @COUNT@, @VOLTAGE@};

typedef struct {
    fmi3Byte* bytes;
    size_t size;
} Image;

static ModelInstance* start(const char* name) {
    ModelInstance* m = fmi3InstantiateCoSimulation(name, "@TOKEN@", NULL, false,
        false, false, false, NULL, 0, NULL, NULL, NULL);
    assert(m != NULL);
    assert(fmi3EnterInitializationMode(m, false, 0, 0, false, 0) == fmi3OK);
    assert(fmi3ExitInitializationMode(m) == fmi3OK);
    return m;
}

static void advance(ModelInstance* m, int tick, double value) {
    fmi3Boolean event, terminate, early;
    double last;
    assert(fmi3SetFloat64(m, &command, 1, &value, 1) == fmi3OK);
    assert(fmi3DoStep(m, tick*interval, interval, false, &event, &terminate, &early, &last) == fmi3OK);
    assert(!event && !terminate && !early && last == (tick + 1)*interval);
}

static Image serialize(ModelInstance* m, fmi3FMUState state) {
    Image image = {0};
    assert(fmi3SerializedFMUStateSize(m, state, &image.size) == fmi3OK);
    image.bytes = malloc(image.size);
    assert(image.bytes != NULL);
    assert(fmi3SerializeFMUState(m, state, image.bytes, image.size) == fmi3OK);
    return image;
}

static Image capture(ModelInstance* m) {
    fmi3FMUState state = NULL;
    assert(fmi3GetFMUState(m, &state) == fmi3OK);
    Image image = serialize(m, state);
    assert(fmi3FreeFMUState(m, &state) == fmi3OK && !state);
    return image;
}

static void equal_images(Image left, Image right) {
    assert(left.size == right.size);
    assert(memcmp(left.bytes, right.bytes, left.size) == 0);
}

/* Recompute the checksum to exercise the identity and structural checks. */
static void resign(Image image) {
    uint64_t hash = UINT64_C(14695981039346656037);
    const size_t payload = image.size - 8;
    for (size_t i = 0; i < payload; ++i) {
        hash = (hash ^ image.bytes[i]) * UINT64_C(1099511628211);
    }
    for (size_t i = 0; i < 8; ++i) {
        image.bytes[payload + i] = (fmi3Byte)(hash >> (8*i));
    }
}

static void check_rejected_images(ModelInstance* m, Image checkpoint, fmi3FMUState* decoded) {
    const fmi3FMUState previous = *decoded;
    const size_t key = m->rmc_keep_s[0];
    Image before = capture(m);
    assert(fmi3DeserializeFMUState(m, checkpoint.bytes, checkpoint.size - 1, decoded) == fmi3Error);
    assert(*decoded == previous);

    Image forged = {malloc(checkpoint.size), checkpoint.size};
    assert(forged.bytes);
    memcpy(forged.bytes, checkpoint.bytes, forged.size);
    forged.bytes[forged.size/2] ^= 1;
    assert(fmi3DeserializeFMUState(m, forged.bytes, forged.size, decoded) == fmi3Error);
    assert(*decoded == previous);
    memcpy(forged.bytes, checkpoint.bytes, forged.size);
    forged.bytes[sizeof("Rumoca-CS-state-v1:") - 1] ^= 1;
    resign(forged);
    assert(fmi3DeserializeFMUState(m, forged.bytes, forged.size, decoded) == fmi3Error);
    assert(*decoded == previous);
    memcpy(forged.bytes, checkpoint.bytes, forged.size);
    forged.bytes[sizeof("Rumoca-CS-state-v1:" "@TOKEN@")] = 2;
    resign(forged);
    assert(fmi3DeserializeFMUState(m, forged.bytes, forged.size, decoded) == fmi3Error);
    assert(*decoded == previous);
    free(forged.bytes);

    assert(m->rmc_keep_s[0] == key);
    Image after = capture(m);
    equal_images(before, after);
    free(before.bytes);
    free(after.bytes);
    Image still_decoded = serialize(m, *decoded);
    equal_images(checkpoint, still_decoded);
    free(still_decoded.bytes);
}

static void read_outputs(ModelInstance* m, double values[OUTPUT_COUNT]) {
    assert(fmi3GetFloat64(m, outputs, OUTPUT_COUNT, values, OUTPUT_COUNT) == fmi3OK);
}

int main(void) {
    ModelInstance* source = start("source");
    ModelInstance* receiver = start("receiver");
    for (int tick = 0; tick < FIRST_TICK; ++tick) {
        advance(source, tick, 0.5);
        advance(receiver, tick, -0.25);
    }
    advance(receiver, FIRST_TICK, -0.25);
    assert(source->rmc_keep_s[0] && receiver->rmc_keep_s[0]);
    assert(source->rmc_keep_d != receiver->rmc_keep_d);

    Image checkpoint = capture(source);
    fmi3FMUState decoded = NULL;
    assert(fmi3DeserializeFMUState(receiver, checkpoint.bytes, checkpoint.size, &decoded) == fmi3OK);
    check_rejected_images(receiver, checkpoint, &decoded);

    double expected[LAST_TICK - FIRST_TICK][OUTPUT_COUNT];
    for (int tick = FIRST_TICK; tick < LAST_TICK; ++tick) {
        advance(source, tick, tick*0.25);
        read_outputs(source, expected[tick - FIRST_TICK]);
        assert(expected[tick - FIRST_TICK][2] == tick + 1);
    }
    fmi3FreeInstance(source);

    double* const receiver_doubles = receiver->rmc_keep_d;
    size_t* const receiver_sizes = receiver->rmc_keep_s;
    for (int replay = 0; replay < 2; ++replay) {
        assert(receiver->rmc_keep_s[0]);
        assert(fmi3SetFMUState(receiver, decoded) == fmi3OK);
        assert(receiver->rmc_keep_d == receiver_doubles && receiver->rmc_keep_s == receiver_sizes);
        assert(!receiver->rmc_keep_s[0]);
        for (int tick = FIRST_TICK; tick < LAST_TICK; ++tick) {
            double values[OUTPUT_COUNT];
            advance(receiver, tick, tick*0.25);
            read_outputs(receiver, values);
            assert(memcmp(values, expected[tick - FIRST_TICK], sizeof values) == 0);
            assert(receiver->rmc_keep_s[0]);
        }
    }
    assert(fmi3FreeFMUState(receiver, &decoded) == fmi3OK && !decoded);
    fmi3FreeInstance(receiver);
    free(checkpoint.bytes);
    return 0;
}

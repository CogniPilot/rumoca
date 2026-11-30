#ifndef RMC_FMI3_PACKET_WIRE_H
#define RMC_FMI3_PACKET_WIRE_H

#include <stdint.h>

/* Offsets index the corresponding typed device arrays. */
typedef struct {
    uint32_t first_ref, ref_count, first_value, value_count, logical;
} RmcFmi3PacketRun;

typedef struct {
    uint32_t input_start, input_count, output_start, output_count;
} RmcFmi3PacketLane;

#endif

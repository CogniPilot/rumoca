/* QEMU MPS2 AN500 test image only. This is not an STM32 memory map. */
ENTRY(reset_handler)
MEMORY {
    code (rx) : ORIGIN = 0x00000000, LENGTH = 4M
    ram (rwx) : ORIGIN = 0x20000000, LENGTH = 4M
}
SECTIONS {
    .vectors : { LONG(ORIGIN(ram) + LENGTH(ram)) LONG(reset_handler | 1) } >code
    .text : { *(.text*) *(.rodata*) } >code
    .data : { *(.data*) } >ram
    .bss (NOLOAD) : { *(.bss*) *(COMMON) } >ram
}

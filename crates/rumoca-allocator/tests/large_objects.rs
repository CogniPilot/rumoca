//! A freed object larger than one mimalloc arena chunk gives its address
//! space back (SPEC_0041 §6), so buffers that grow step by step do not
//! accumulate reservations against an address-space limit (`RLIMIT_AS`).

#![cfg(target_os = "linux")]

#[global_allocator]
static GLOBAL: rumoca_allocator::ProcessAllocator = rumoca_allocator::ProcessAllocator;

const MIB: usize = 1024 * 1024;

/// The process's mapped address space, in bytes (`VmSize`).
fn address_space() -> usize {
    let status = std::fs::read_to_string("/proc/self/status").expect("read /proc/self/status");
    let kib: usize = status
        .lines()
        .find_map(|line| line.strip_prefix("VmSize:"))
        .and_then(|rest| rest.trim().strip_suffix("kB"))
        .and_then(|kib| kib.trim().parse().ok())
        .expect("VmSize line in kB");
    kib * 1024
}

/// Twelve buffers of 48 to 576 MiB, each freed before the next and larger
/// than any before it, as a growing scratch buffer is. With objects of this
/// size placed in arenas, each one needs a fresh arena sized for it, and
/// none is released: about 4 GiB stays reserved. Mapped by the operating
/// system instead, each is unmapped when it is freed.
#[test]
fn growing_large_buffers_do_not_accumulate_address_space() {
    let before = address_space();
    for step in 1..=12 {
        let len = step * 48 * MIB;
        let mut buffer = Vec::<u8>::with_capacity(len);
        buffer.push(1);
        std::hint::black_box(&buffer);
    }
    let grown = address_space().saturating_sub(before);
    assert!(
        grown < 64 * MIB,
        "freed large buffers left {} MiB of address space reserved",
        grown / MIB
    );
}

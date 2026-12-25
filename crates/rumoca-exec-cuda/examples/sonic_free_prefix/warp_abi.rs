//! By-value argument words for the pinned Warp launch layout.

use super::Arg;
use rumoca_exec_cuda::CUdeviceptr;

const fn word_pair(low: usize, high: usize) -> u64 {
    (low as u64) | ((high as u64) << 32)
}

pub(super) fn domain(shape: &[usize], lanes_per_coordinate: usize) -> Arg {
    assert!((1..=3).contains(&shape.len()));
    let mut words = vec![word_pair(shape[0], shape.get(1).copied().unwrap_or(0))];
    if let Some(&third) = shape.get(2) {
        words.push(third as u64);
    }
    words.extend([
        (shape.iter().product::<usize>() * lanes_per_coordinate) as u64,
        lanes_per_coordinate as u64,
    ]);
    Arg::Aggregate(words.into_boxed_slice())
}

pub(super) fn contiguous(data: CUdeviceptr, element_bytes: usize, shape: &[usize]) -> Arg {
    let mut sizes = [0; 4];
    let mut strides = [0; 4];
    let mut stride = element_bytes;
    for (axis, &extent) in shape.iter().enumerate().rev() {
        sizes[axis] = extent;
        strides[axis] = stride;
        stride *= extent;
    }
    Arg::Aggregate(Box::new([
        data,
        0,
        word_pair(sizes[0], sizes[1]),
        word_pair(sizes[2], sizes[3]),
        word_pair(strides[0], strides[1]),
        word_pair(strides[2], strides[3]),
        shape.len() as u64,
    ]))
}

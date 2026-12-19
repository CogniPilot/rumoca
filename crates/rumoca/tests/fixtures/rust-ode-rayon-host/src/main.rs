//! Refreshes a rust-ode module (`generated.rs`, written by the test) and
//! prints the bits of every entry of `y`, one per line, or `fail`. Each
//! argument `slot=value` sets `y[slot]` before the refresh.
#[allow(dead_code)]
mod generated;

fn main() {
    let mut p = generated::DEFAULT_P.to_vec();
    let mut y = vec![0.0; generated::Y_LEN];
    for argument in std::env::args().skip(1) {
        let (slot, value) = argument.split_once('=').expect("slot=value");
        y[slot.parse::<usize>().expect("a slot")] = value.parse().expect("a value");
    }
    let refreshed = generated::init_params(&mut p)
        .and_then(|()| generated::refresh_algebraics(0.0, &mut y, &p));
    match refreshed {
        Ok(()) => {
            for value in y {
                println!("{:016x}", value.to_bits());
            }
        }
        Err(_) => println!("fail"),
    }
}

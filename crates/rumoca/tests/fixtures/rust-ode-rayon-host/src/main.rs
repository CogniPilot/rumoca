//! Refreshes a rust-ode module (`generated.rs`, written by the test).
//!
//! - `slot=value ...`: set `y[slot]`, refresh once, and print the bits of
//!   every entry of `y`, one per line, or `fail`.
//! - `calls input outputs value ...`: call the module as an FMI driver calls
//!   its unit. For each value, set the named input and refresh, then print
//!   `status 0` and the bits of each named output (comma-separated), one per
//!   line, or `status 3` (`fmi3Error`) when the refresh fails.
#[allow(dead_code)]
mod generated;

fn main() {
    let arguments: Vec<String> = std::env::args().skip(1).collect();
    match arguments.split_first() {
        Some((mode, rest)) if mode == "calls" => calls(rest),
        _ => refresh(&arguments),
    }
}

fn refresh(arguments: &[String]) {
    let mut p = generated::DEFAULT_P.to_vec();
    let mut y = vec![0.0; generated::Y_LEN];
    for argument in arguments {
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

fn calls(arguments: &[String]) {
    let [input, outputs, values @ ..] = arguments else {
        panic!("calls input outputs value ...");
    };
    let input = generated::p_slot(input).expect("the input is a slot of p");
    let outputs: Vec<usize> = outputs
        .split(',')
        .map(|name| generated::y_slot(name).expect("each output is a slot of y"))
        .collect();
    let mut p = generated::DEFAULT_P.to_vec();
    for value in values {
        p[input] = value.parse().expect("an input value");
        let mut y = vec![0.0; generated::Y_LEN];
        let refreshed = generated::init_params(&mut p)
            .and_then(|()| generated::refresh_algebraics(0.0, &mut y, &p));
        match refreshed {
            Ok(()) => {
                println!("status 0");
                for &slot in &outputs {
                    println!("{:016x}", y[slot].to_bits());
                }
            }
            Err(_) => println!("status 3"),
        }
    }
}

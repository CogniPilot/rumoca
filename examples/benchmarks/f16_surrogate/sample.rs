//! Pipe little-endian f64 rows through the compiler's stateless Modelica evaluator.
use std::io::{self, Read, Write};

#[cfg_attr(check_fit, path = "CheckLoads_ode.rs")]
#[cfg_attr(not(check_fit), path = "TrainLoads_ode.rs")]
mod kernel;

fn main() -> io::Result<()> {
    let mut bytes = Vec::new();
    io::stdin().lock().read_to_end(&mut bytes)?;
    let mut output = io::BufWriter::new(io::stdout().lock());
    let start = kernel::p_slot("x").expect("flight input");
    assert_eq!(kernel::Y_LEN, 6);
    assert_eq!(kernel::y_slot("load"), Some(0));
    assert_eq!(bytes.len() % (8 * 16), 0);
    let mut p = kernel::DEFAULT_P;
    let mut y = [0.; kernel::Y_LEN];
    for row in bytes.chunks_exact(8 * 16) {
        for (value, block) in p[start..start + 16].iter_mut().zip(row.chunks_exact(8)) {
            *value = f64::from_le_bytes(block.try_into().unwrap());
        }
        kernel::init_params(&mut p).unwrap();
        kernel::refresh_algebraics(0., &mut y, &p).unwrap();
        for value in y {
            output.write_all(&value.to_le_bytes())?;
        }
    }
    output.flush()
}

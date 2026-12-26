//! Verify the complete factor writes in the diagnostic inertia cubins.

use super::{
    Abi, Buffers, CudaDriver, CudaGraph, DOFS, FactorOutput, OUTPUTS, PINNED_ENTRY, Path,
    ReplayInputs, Result, STEPS, Seek, SeekFrom, WORD, bind_pinned_graph, check_outputs,
    init_state,
};
use rumoca_exec_cuda::CUstream;

mod pivots;

const FACTOR_CELLS: usize = DOFS * DOFS;
const SEED: [u8; 2] = [0xa5, 0x5a];
const PIVOT_WORLDS: usize = 320;

fn check_factors(
    stock: &[u8],
    candidate: &[u8],
    columns: usize,
    step: usize,
    solve: usize,
) -> Result<()> {
    for (index, (expected, actual)) in stock
        .as_chunks::<WORD>()
        .0
        .iter()
        .zip(candidate.as_chunks::<WORD>().0)
        .enumerate()
    {
        if *expected == [SEED[0]; WORD] || *actual == [SEED[1]; WORD] || expected != actual {
            let world = index / columns;
            let slot = index % columns;
            let field = if slot == FACTOR_CELLS {
                "first failed pivot".to_owned()
            } else {
                format!("factor [{},{}]", slot / DOFS, slot % DOFS)
            };
            return Err(format!(
                "Inertia {field} at snapshot {step}, solve {solve}, world {world}: expected {expected:02x?}, got {actual:02x?}. Unwritten buffers retain the prefill bytes."
            )
            .into());
        }
    }
    Ok(())
}

struct Publisher<'driver> {
    graph: CudaGraph<'driver>,
    factors: [FactorOutput; 2],
    seed: Vec<u8>,
}

impl<'driver> Publisher<'driver> {
    fn new(
        driver: &'driver CudaDriver,
        cubin: &Path,
        buffers: &Buffers,
        columns: usize,
        seed: u8,
    ) -> Result<Self> {
        let bytes = columns * buffers.worlds * WORD;
        let allocate = || -> Result<_> {
            Ok(FactorOutput {
                data: driver.alloc_bytes(bytes)?,
                columns,
            })
        };
        let factors = [allocate()?, allocate()?];
        Ok(Self {
            graph: bind_pinned_graph(driver, cubin, PINNED_ENTRY, buffers, factors.map(Some))?,
            factors,
            seed: vec![seed; bytes],
        })
    }

    fn launch(&self, driver: &CudaDriver, stream: CUstream) -> Result<()> {
        for factor in self.factors {
            driver.copy_bytes_h2d(factor.data, &self.seed)?;
        }
        // The launches share inputs and complete before any host readback.
        unsafe { self.graph.enqueue(stream)? };
        driver.stream_synchronize(stream)?;
        Ok(())
    }
}

pub(crate) fn compare_factors(
    candidate: &Path,
    archive: &Path,
    reference: &Path,
    check_pivots: bool,
) -> Result<()> {
    let driver = CudaDriver::new()?;
    let mut inputs = ReplayInputs::new(&driver, archive, Abi::Pinned)?;
    let worlds = inputs.buffers.worlds;
    if check_pivots && worlds != PIVOT_WORLDS {
        return Err(
            format!("the exhaustive failed-pivot suite requires {PIVOT_WORLDS} worlds").into(),
        );
    }
    let mut stock_buffers = inputs.buffers.clone();
    for &(field, _) in OUTPUTS {
        stock_buffers.fields.remove(field);
    }
    init_state(&driver, OUTPUTS, &mut stock_buffers)?;

    let columns = FACTOR_CELLS + usize::from(check_pivots);
    let bytes = columns * worlds * WORD;
    let publishers = [
        Publisher::new(&driver, reference, &stock_buffers, columns, SEED[0])?,
        Publisher::new(&driver, candidate, &inputs.buffers, columns, SEED[1])?,
    ];
    let mut readback = [vec![0; bytes], vec![0; bytes]];
    let stream = driver.stream_create()?;
    for step in 0..STEPS {
        inputs.upload(&driver, step)?;
        let buffers = [&stock_buffers, &inputs.buffers];
        let offset = inputs.trace.outputs.stream_position()?;
        for (engine, publisher) in publishers.iter().enumerate() {
            publisher.launch(&driver, stream)?;
            inputs.trace.outputs.seek(SeekFrom::Start(offset))?;
            check_outputs(
                &driver,
                buffers[engine],
                &mut inputs.trace.outputs,
                step,
                OUTPUTS,
            )?;
        }
        for (solve, _) in OUTPUTS.iter().enumerate() {
            for (engine, host) in readback.iter_mut().enumerate() {
                driver.copy_bytes_d2h(host, publishers[engine].factors[solve].data)?;
            }
            check_factors(&readback[0], &readback[1], columns, step, solve)?;
        }
    }
    println!(
        "Matched {} published factor words over {worlds} worlds × {STEPS} snapshots",
        OUTPUTS.len() * FACTOR_CELLS * worlds * STEPS
    );
    if check_pivots {
        pivots::compare(
            &driver,
            stream,
            archive,
            &publishers,
            [&stock_buffers, &inputs.buffers],
        )?;
    }
    driver.stream_destroy(stream)?;
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn rejects_unwritten_factor_words() {
        let factor = 1.0f32.to_le_bytes();
        assert!(check_factors(&factor, &factor, FACTOR_CELLS, 0, 0).is_ok());
        assert!(check_factors(&[SEED[0]; WORD], &[SEED[1]; WORD], FACTOR_CELLS, 0, 0).is_err());
        assert!(check_factors(&[SEED[0]; WORD], &[SEED[0]; WORD], FACTOR_CELLS, 0, 0).is_err());
        assert!(check_factors(&[SEED[1]; WORD], &[SEED[1]; WORD], FACTOR_CELLS, 0, 0).is_err());
    }
}

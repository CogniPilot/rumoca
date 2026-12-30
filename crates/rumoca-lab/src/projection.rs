//! Bind scalar scene projections compiled from Rumoca.Rendering.
macro_rules! scene_projection {
    ($name:ident, $file:literal) => {
        #[allow(dead_code, non_snake_case, unused_variables)]
        mod $name {
            include!(concat!(
                env!("OUT_DIR"),
                "/crates/rumoca-lab/src/scene/generated/",
                $file,
                ".rs"
            ));

            pub(super) fn sample<const N: usize>(
                inputs: &[f64; P_LEN],
                outputs: [&str; N],
            ) -> Result<[f64; N], String> {
                let mut y = [0.; Y_LEN];
                refresh_algebraics(0., &mut y, inputs)
                    .map_err(|_| concat!($file, " evaluation failed"))?;
                Ok(outputs.map(|name| y[y_slot(name).expect("scene output")]))
            }
        }
    };
}

pub(crate) use scene_projection;

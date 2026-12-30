//! Fixed-size Modelica sampling. Resolve named slots once per class, so the
//! compiler may reorder unknowns without changing the geometry or image code.
macro_rules! terrain_models {
    (survey; $($bindings:tt)*) => {
        #[cfg(terrain_survey)]
        terrain_models! { city; $($bindings)* }
    };
    (city; $($(#[$guard:meta])? $name:ident: $class:ident $(.$sub:ident)? ($($input:ident),*) -> ($($output:ident),*);)*) => {
        $(
        $(#[$guard])?
        pub(crate) mod $name {
            #[allow(dead_code, unexpected_cfgs,non_snake_case,clippy::all,clippy::too_many_lines,clippy::excessive_nesting)]
            pub(crate) mod model {
                include!(concat!(env!("OUT_DIR"),"/",stringify!($name),".rs"));
            }
            use std::sync::OnceLock;
            const INPUTS: &[&str]=&[$(stringify!($input)),*];
            const OUTPUTS: &[&str]=&[$(stringify!($output)),*];
            const N: usize=INPUTS.len();
            const M: usize=OUTPUTS.len();
            static SLOTS: OnceLock<([usize;N],[usize;M])>=OnceLock::new();

            pub(crate) fn evaluate(values:[f64;N])->[f64;M] {
                let (params,outputs)=SLOTS.get_or_init(||(
                    std::array::from_fn(|i|model::p_slot(INPUTS[i]).expect(INPUTS[i])),
                    std::array::from_fn(|i|model::y_slot(OUTPUTS[i]).expect(OUTPUTS[i])),
                ));
                let mut p=model::DEFAULT_P;
                for (&slot,value) in params.iter().zip(values){p[slot]=value;}
                let mut y=[0.;model::Y_LEN];
                model::refresh_algebraics(0.,&mut y,&p).expect(stringify!($name));
                outputs.map(|i|y[i])
            }
        }
        )*
    }
}
include!("../bindings.rs");

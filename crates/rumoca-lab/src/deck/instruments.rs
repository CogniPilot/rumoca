//! Typed inputs and outputs for cockpit instruments, charts and match sound.
//! Resolve by name so that changing declaration or equation order leaves the
//! browser and native display adapters in agreement.
macro_rules! instrument {
    ($name:ident, [$($input:ident),+], [$($output:ident),+], $real:ty) => {
        #[allow(non_snake_case)]
        pub(crate) mod $name {
            #[allow(dead_code, unused_variables)]
            mod kernel {
                include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/deck/generated/", stringify!($name), ".rs"));
            }
            pub struct Input { $(pub $input: $real),+ }
            pub struct Output { $(pub $output: $real),+ }
            impl Input {
                pub fn project(self) -> Output {
                    let mut p = kernel::DEFAULT_P;
                    $(p[kernel::p_slot(stringify!($input)).expect("instrument input")] = self.$input.into();)+
                    let mut y = [0.; kernel::Y_LEN];
                    kernel::refresh_algebraics(0., &mut y, &p).expect("instrument layout");
                    Output {
                        $($output: y[kernel::y_slot(stringify!($output)).expect("instrument output")] as $real),+
                    }
                }
            }
        }
    };
}

include!(concat!(
    env!("OUT_DIR"),
    "/crates/rumoca-lab/src/deck/generated/instruments.rs"
));

pub(super) struct Horizon {
    pub origin: [f32; 2],
    pub bank: f32,
    pub aspect: f32,
}

impl Horizon {
    fn project(&self, dx: f32, dy: f32) -> BankPoint::Output {
        BankPoint::Input {
            originX: self.origin[0],
            originY: self.origin[1],
            dx,
            dy,
            aspect: self.aspect,
            bank: self.bank,
        }
        .project()
    }

    pub fn point(&self, x: f32, y: f32) -> [f32; 2] {
        let p = self.project(x, y);
        [p.x, p.y]
    }

    pub fn rotation(&self) -> [f32; 2] {
        let p = self.project(0., 0.);
        [p.sine, p.cosine]
    }
}

impl StoreStatus::Output {
    pub fn caption(self, labels: [&'static str; 4]) -> &'static str {
        labels[self.status as usize]
    }
}

impl ApproachBars::Output {
    pub fn paint(&self, canvas: &mut super::Image, width: f32, pen: super::drawing::Color) {
        if self.showLoc > 0. {
            canvas.line([self.barX, self.top], [self.barX, self.bottom], width, pen);
        }
        if self.showGs > 0. {
            canvas.line([self.left, self.barY], [self.right, self.barY], width, pen);
        }
    }
}

#[cfg(test)]
mod tests;

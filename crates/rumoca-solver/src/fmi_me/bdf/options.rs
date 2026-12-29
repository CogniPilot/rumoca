//! Concrete options owned by the BDF numerical adapter.

/// Method implemented by this adapter. No method selector lives in common ME.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub enum BdfMethod {
    #[default]
    Bdf,
}

/// Backend configuration; common tolerances and nominals remain host-owned.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct BdfOptions {
    pub method: BdfMethod,
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn concrete_default_keeps_the_existing_bdf_method() {
        assert_eq!(BdfOptions::default().method, BdfMethod::Bdf);
    }
}

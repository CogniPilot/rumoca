//! Bounded layout reuse across interleaved named reads of a fixed signal index.

use super::{RuntimeSolveError, reserve_runtime_vec_capacity};

/// The caller owns the signal index and invalidates these positions when it
/// changes. Never retain the signal values or rely on a borrowed slice address.
#[derive(Clone, Default)]
pub(crate) struct RequestCache<T> {
    recent: Vec<(Vec<String>, T)>,
}

impl<T> RequestCache<T> {
    pub(crate) fn resolve<N: AsRef<str>>(
        &mut self,
        names: &[N],
        build: impl FnOnce() -> Result<T, RuntimeSolveError>,
    ) -> Result<&T, RuntimeSolveError> {
        const MAX_LAYOUTS: usize = 3;
        let matching = self.recent.iter().position(|(keys, _)| {
            keys.len() == names.len()
                && keys
                    .iter()
                    .map(String::as_str)
                    .eq(names.iter().map(AsRef::as_ref))
        });
        if let Some(i) = matching {
            if i > 0 {
                self.recent[..=i].rotate_right(1);
            }
        } else {
            let mut keys = Vec::new();
            reserve_runtime_vec_capacity(&mut keys, names.len(), "selected names")?;
            keys.extend(names.iter().map(|name| name.as_ref().to_owned()));
            let layout = build()?;
            if self.recent.len() == MAX_LAYOUTS {
                self.recent.pop();
            }
            self.recent.insert(0, (keys, layout));
        }
        Ok(&self.recent[0].1)
    }
}

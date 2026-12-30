//! Map the weather sampled for a view to the corresponding world field inputs.

const INPUTS: [&str; 3] = ["sceneWindEast", "sceneWindNorth", "sceneSeaState"];

#[derive(Default)]
pub struct Environment {
    connected: bool,
    conditions: Option<[f64; 3]>,
}

impl Environment {
    pub fn connect(&mut self, names: &[String]) {
        self.connected = INPUTS
            .iter()
            .all(|field| names.iter().any(|name| name == field));
    }

    pub fn update(&mut self, east: f64, north: f64, sea_state: f64) {
        if east.is_finite() && north.is_finite() && (0.0..=1.0).contains(&sea_state) {
            self.conditions = Some([east, north, sea_state]);
        }
    }

    pub fn wind(&self) -> [f64; 2] {
        self.conditions
            .map(|[east, north, _]| [east, north])
            .unwrap_or_default()
    }

    pub fn append(&self, commands: &mut Vec<(String, f64)>) {
        if self.connected
            && let Some(conditions) = self.conditions
        {
            commands.extend(INPUTS.into_iter().map(str::to_owned).zip(conditions));
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn only_complete_sessions_receive_atomic_weather_updates() {
        let mut field = Environment::default();
        let names = INPUTS.map(str::to_owned);
        let mut sent = vec![];
        field.connect(&names[..2]);
        field.update(3., -2., 0.75);
        field.append(&mut sent);
        assert!(sent.is_empty());
        field.connect(&names);
        field.update(f64::NAN, 2., 0.);
        field.update(0., 0., 1.1);
        field.append(&mut sent);
        assert_eq!(
            sent,
            names.into_iter().zip([3., -2., 0.75]).collect::<Vec<_>>()
        );
    }
}

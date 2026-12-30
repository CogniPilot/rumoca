//! Select the installed maps before resolving their FFI, chart and survey assets.
use std::collections::BTreeSet;

#[derive(Default)]
pub(super) struct Publication {
    geographic: bool,
    replaced: BTreeSet<String>,
}

impl Publication {
    pub(super) fn install(&mut self, ids: Vec<String>) {
        self.geographic = true;
        self.replaced.extend(ids);
    }

    pub(super) fn includes(&self, package: &str, name: &str, entry: &str, survey: bool) -> bool {
        if !self.geographic {
            return true;
        }
        // Catalog IDs omit the standard pack prefix. Other packs stay
        // qualified, even if they contain a class with the same name.
        let model = format!("{package}.{name}.{entry}");
        let id = model.strip_prefix("RumPakStd.").unwrap_or(&model);
        !(survey || self.replaced.contains(id) || self.replaced.contains(&model))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn standalone_maps_remain_available_without_a_geographic_provider() {
        let catalog = Publication::default();
        assert!(catalog.includes("RumPakStd.Worlds", "Park", "World", false));
        assert!(catalog.includes("Other.Worlds", "Depot", "World", true));
    }

    #[test]
    fn geographic_catalog_uses_exact_class_ids_and_omits_baked_surveys() {
        let mut catalog = Publication::default();
        catalog.install(vec![
            "Worlds.Park.World".into(),
            "Other.Worlds.Port.World".into(),
        ]);
        catalog.install(vec!["RumPakStd.Worlds.Valley.Site".into()]);
        assert!(!catalog.includes("RumPakStd.Worlds", "Park", "World", false));
        assert!(!catalog.includes("Other.Worlds", "Port", "World", false));
        assert!(!catalog.includes("RumPakStd.Worlds", "Valley", "Site", false));
        assert!(!catalog.includes("Other.Worlds", "Depot", "World", true));
        assert!(catalog.includes("Other.Worlds", "Park", "World", false));
        assert!(catalog.includes("RumPakStd.Worlds", "Valley", "World", false));
    }
}

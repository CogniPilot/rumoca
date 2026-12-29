use super::super::{
    Action, pad,
    ui::{FIELD, SELECT, TEXT, full},
};
use super::{Display, Id, inspection_caption};
use bevy::prelude::*;
use rumoca_lab::{
    Panel,
    actions::{InspectionLayer, InspectionMode, inspection_layer, wave_view},
};

impl Display {
    fn inspection_mode(&self, layer: InspectionLayer, selecting: bool) -> InspectionMode {
        layer.display(
            selecting,
            self.physics,
            self.layer(layer.toggle),
            wave_view(self.preferences.value(Id::WaveLayer)).samples,
        )
    }

    pub(in crate::launch) fn inspect(
        &mut self,
        panel: &Panel,
        item: Option<(&'static str, usize)>,
    ) {
        self.part = item;
        self.part_group = None;
        self.section = None;
        self.page = 0;
        let Some((name, _)) = item else { return };
        let Some(set) = panel.paths.iter().find(|set| set.caption == name) else {
            return;
        };
        let Some(layer) = inspection_layer(set.layer) else {
            return;
        };
        let next = self.inspection_mode(layer, true);
        self.physics = next.physics;
        if self.layer(layer.toggle) != next.layer {
            self.toggle_layer(layer.toggle);
        }
        if next.request_samples {
            self.preferences.select(Id::WaveLayer, layer.sample_mode);
        }
    }
    pub(super) fn visible_part(&self, panel: &Panel) -> Option<(&'static str, usize)> {
        let (caption, index) = self.part?;
        let set = panel.paths.iter().find(|set| set.caption == caption)?;
        let layer = inspection_layer(set.layer)?;
        self.inspection_mode(layer, false)
            .visible
            .then_some((caption, index))
    }
}

pub(in crate::launch) fn part_menu(
    p: &mut ChildSpawnerCommands,
    display: &Display,
    panel: &Panel,
    size: usize,
) {
    let size = size.max(1);
    let selected = display.visible_part(panel);
    let current = panel
        .paths
        .iter()
        .find(|s| Some(s.caption) == display.part_group);
    if let Some(set) = current {
        let stride = if set.layout == "vectors" {
            set.knots
        } else {
            1
        };
        let count = set.strips * set.knots / stride;
        let pages = count.div_ceil(size).max(1);
        let page = display.page.min(pages - 1);
        for n in (0..count).skip(page * size).take(size) {
            let j = n * stride;
            let text = inspection_caption(set, &[], j / set.knots, j % set.knots);
            let point = Some((set.caption, j));
            let color = if point == selected { SELECT } else { FIELD };
            full(p, &text, Action::Inspect(point), color, TEXT, 36.);
        }
        pad::pagination(p, page, pages);
    } else {
        let size = size.saturating_sub(1).max(1);
        let entries = panel
            .paths
            .iter()
            .filter(|s| inspection_layer(s.layer).is_some())
            .collect::<Vec<_>>();
        let pages = entries.len().div_ceil(size).max(1);
        let page = display.page.min(pages - 1);
        let color = if selected.is_none() { SELECT } else { FIELD };
        full(
            p,
            Id::InspectPart.widget().choices[0].label,
            Action::Inspect(None),
            color,
            TEXT,
            36.,
        );
        for set in entries.iter().skip(page * size).take(size) {
            let color = if selected.is_some_and(|(name, _)| name == set.caption) {
                SELECT
            } else {
                FIELD
            };
            full(
                p,
                set.caption,
                Action::InspectGroup(set.caption),
                color,
                TEXT,
                36.,
            );
        }
        pad::pagination(p, page, pages);
    }
}

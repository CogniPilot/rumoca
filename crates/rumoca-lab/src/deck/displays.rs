use super::{
    Deck, Page, Reader, Screen, Surface,
    controls::Action,
    drawing::{AMBER, CLEAR, CYAN, DARK, GREEN, Image, WHITE, ink},
    instruments::{
        ApproachBars, AttitudeMark, ConditionBar, ConsoleKnob, ConsoleRow, Horizon, RimKey,
        RosePoint, StoreStatus,
    },
    panel,
    readout::{self, Source},
};

impl Surface {
    fn console(self) -> Option<&'static panel::Console> {
        match self {
            Self::ConsoleLeft => Some(&panel::PORT),
            Self::ConsoleRight => Some(&panel::STARBOARD),
            _ => None,
        }
    }

    fn row(self, v: f32) -> Option<ConsoleRow::Output> {
        let d = self.console()?;
        Some(
            ConsoleRow::Input {
                v,
                height: self.size()[1] as f32,
                top: d.top,
                spacing: d.spacing,
                first: d.firstButton as f32,
            }
            .project(),
        )
    }

    pub fn console_key(self, v: f32) -> Option<usize> {
        if !v.is_finite() {
            return None;
        }
        let id = self.row(v)?.key as usize;
        panel::button(id).map(|_| id)
    }
}

impl Deck {
    pub(super) fn draw_console(&self, surface: Surface, img: &mut Image, read: &Reader<'_>) {
        let Some(layout) = surface.console() else {
            return;
        };
        img.clear(ink(panel::PALETTE.console as u32));
        let count = surface.row(0.).expect("console surface").count as usize;
        for i in 0..count {
            let id = layout.firstButton as usize + i;
            let Some(button) = panel::button(id) else {
                continue;
            };
            let row = ConsoleKnob::Input {
                row: i as f32,
                top: layout.top,
                spacing: layout.spacing,
                captionOffset: layout.captionOffset,
                valueOffset: layout.valueOffset,
                separatorHeight: layout.separatorHeight as f32,
            }
            .project();
            let color = if self.hover == id { CYAN } else { WHITE };
            let on = self.selected(id, read);
            let value = match button.action {
                Action::Flood => format!("{:.0}%", 100. * self.flood),
                Action::Brightness => format!("{:.0}%", 100. * self.screens[0].brightness),
                _ => if on { layout.enabled } else { layout.disabled }.into(),
            };
            if i > 0 {
                img.rect(
                    layout.separatorX,
                    row.dividerY as i32,
                    layout.separatorWidth,
                    layout.separatorHeight,
                    ink(panel::PALETTE.separator as u32),
                );
            }
            img.text(
                layout.label,
                row.labelY,
                layout.captionSize,
                color,
                button.caption,
            );
            img.circle(layout.knob, row.knobY, layout.radius, layout.weight, color);
            let pen = if on || matches!(button.action, Action::Brightness) {
                GREEN
            } else {
                WHITE
            };
            img.text(layout.label, row.valueY, layout.valueSize, pen, &value);
        }
    }

    pub(super) fn draw_screen(
        &self,
        surface: Surface,
        img: &mut Image,
        read: &Reader<'_>,
        distance: f32,
    ) {
        let screen = self.screens[surface.side().expect("screen surface")];
        let layer = self.layer(surface, true, true);
        img.clear(DARK);
        if layer.pattern {
            test_pattern(img);
        } else if layer.live {
            match screen.page {
                Page::Stores => stores(img, read),
                Page::Camera => camera(img),
                Page::Flight => flight(img, read),
                Page::Map => map(img, read, screen, distance, self.course),
                Page::Guidance => guidance(img, read, self.course),
                Page::Systems | Page::Fuel => {}
            }
            let sample = |name: &str| {
                if name == "chart.radius" {
                    screen.chart_range(distance)
                } else {
                    read(name)
                }
            };
            readout::rows(img, Source::Screen(screen.page), &sample, screen.metric);
        }
        if layer.labels {
            labels(img, screen);
        }
    }
}

fn test_pattern(img: &mut Image) {
    let p = &panel::TESTCARD;
    let width = img.size()[0] as i32;
    for i in 0..p.bars {
        let intensity = (p.increment * i).clamp(0, 255) as u8;
        let left = i * width / p.bars;
        img.rect(
            left,
            p.top,
            (i + 1) * width / p.bars - left,
            p.height,
            [intensity / 2, intensity, intensity / 2, 255],
        );
    }
    img.circle(p.x, p.y, p.radius, p.weight, WHITE);
    img.text(p.x, p.y, p.size, WHITE, p.caption);
}

fn labels(img: &mut Image, screen: Screen) {
    let rim = &panel::RIM;
    let [width, height] = img.size().map(|x| x as f32);
    let mut background = ink(rim.background as u32);
    background[3] = rim.opacity as u8;
    for i in 0..panel::BEZEL {
        let (label, active) = screen.label(i + 1);
        let RimKey::Output { x, y } = RimKey::Input {
            index: i as f32,
            count: panel::BEZEL as f32,
            width,
            height,
            start: rim.start,
            spacing: rim.spacing,
            insetX: rim.insetX,
            insetY: rim.insetY,
        }
        .project();
        let w = label.chars().count() as i32 * rim.advance + rim.padding;
        img.rect(
            x as i32 - w / 2,
            y as i32 - rim.height / 2,
            w,
            rim.height,
            if active { GREEN } else { background },
        );
        img.text(x, y, rim.size, if active { DARK } else { GREEN }, label);
    }
}

fn camera(img: &mut Image) {
    let v = &super::CAMERA;
    img.clear(CLEAR);
    img.circle(v.x, v.y, v.radius, v.weight, WHITE);
    for d in [-1., 1.] {
        img.line(
            [v.x + d * v.gap, v.y],
            [v.x + d * v.arm, v.y],
            v.stroke,
            WHITE,
        );
        img.line(
            [v.x, v.y + d * v.gap],
            [v.x, v.y + d * v.arm],
            v.stroke,
            WHITE,
        );
    }
}

fn flight(img: &mut Image, read: &Reader<'_>) {
    let a = &panel::ATTITUDE;
    let plane = Horizon {
        origin: [a.x, a.y],
        bank: read(a.bank),
        aspect: 1.,
    };
    let pitch = read(a.pitch);
    let saved = img.clip;
    img.clip = [a.left, a.top, a.right, a.bottom];
    for i in -a.marks..=a.marks {
        let mark = AttitudeMark::Input {
            pitch,
            limit: a.limit,
            step: a.step as f32,
            index: i as f32,
            scale: a.scale,
            horizon: a.horizon,
            tick: a.tick,
        }
        .project();
        img.line(
            plane.point(-mark.span, mark.y),
            plane.point(mark.span, mark.y),
            a.weight,
            if mark.label == 0. { GREEN } else { CYAN },
        );
        if mark.label != 0. {
            img.rotated(
                plane.point(a.label, mark.y),
                a.size,
                GREEN,
                &format!("{:.0}", mark.label),
                plane.rotation(),
            );
        }
    }
    img.clip = saved;
    for sign in [-1., 1.] {
        img.line(
            [a.x + sign * a.gap, a.y],
            [a.x + sign * a.span, a.y],
            a.stroke,
            AMBER,
        );
    }
    img.circle(a.x, a.y, a.radius, a.weight, AMBER);
}

fn map(img: &mut Image, read: &Reader<'_>, screen: Screen, distance: f32, course: Option<u32>) {
    let v = &panel::ROSE;
    img.clear(CLEAR);
    let heading = read(v.heading);
    let view = screen.chart_view(distance, read);
    let polar = |bearing, radius| {
        let point = RosePoint::Input {
            x: v.x,
            y: v.y,
            bearing,
            radius,
            rotation: view.rotation,
        }
        .project();
        [point.px, point.py]
    };
    let mut color = ink(v.ringColor as u32);
    color[3] = v.opacity as u8;
    for r in [v.nearRing, v.farRing] {
        img.circle(v.x, v.y, r, v.weight, color);
    }
    if let Some(c) = course {
        img.line(
            polar(c as f32, -v.course),
            polar(c as f32, v.course),
            v.line,
            AMBER,
        );
    }
    let [x, y] = polar(0., v.label);
    img.text(x, y, v.size, WHITE, v.north);
    for sign in [-1., 1.] {
        let wing = polar(heading + sign * v.angle, v.wing);
        img.line(polar(heading, v.nose), wing, v.stroke, GREEN);
        img.line(wing, polar(heading, -v.tail), v.stroke, GREEN);
    }
    super::traffic::chart(img, read, view);
}

fn guidance(img: &mut Image, read: &Reader<'_>, course: Option<u32>) {
    let g = &panel::DEVIATION;
    let title = course.map_or_else(
        || g.caption.to_owned(),
        |v| format!("{}{}{v:03}", g.caption, g.course),
    );
    img.text(g.x, g.top, g.title, GREEN, &title);
    img.circle(g.x, g.y, g.radius, g.weight, WHITE);
    for i in -g.count..=g.count {
        let t = i as f32 * g.spacing;
        img.circle(g.x + t, g.y, g.dot, g.weight, WHITE);
        img.circle(g.x, g.y + t, g.dot, g.weight, WHITE);
    }
    let unit = g.count as f32 * g.spacing;
    let bars = ApproachBars::Input {
        x: g.x,
        y: g.y,
        span: g.span,
        lateral: read(g.lateral),
        vertical: read(g.vertical),
        horizontal: unit,
        downward: unit,
        localizer: read(g.localizer),
        glide: read(g.glide),
    }
    .project();
    bars.paint(img, g.stroke, GREEN);
    if bars.showLoc <= 0. {
        img.text(g.locX, g.flagY, g.flagSize, AMBER, g.locFlag);
    }
    if bars.showGs <= 0. {
        img.text(g.gsX, g.flagY, g.flagSize, AMBER, g.gsFlag);
    }
}

fn stations(img: &mut Image, rack: u32) {
    let v = &panel::INVENTORY;
    for &(position, bit) in panel::STATIONS {
        let x = v.start + v.spacing * (position - 1) as f32;
        let at = |u: f32, y: f32| [x + u * v.scale, v.baseline + y * v.scale];
        let loaded = rack & (1u32 << bit) != 0;
        let color = if loaded {
            GREEN
        } else {
            ink(v.unloaded as u32)
        };
        img.line(at(-15., 0.), at(15., 0.), 4. * v.scale, color);
        if loaded {
            img.line(at(0., -47.), at(0., 0.), 8. * v.scale, color);
            for d in [-1., 1.] {
                img.line(at(0., -28.), at(10. * d, -18.), 4. * v.scale, color);
                img.line(at(0., -12.), at(14. * d, 0.), 5. * v.scale, color);
            }
        }
    }
}

fn stores(img: &mut Image, read: &Reader<'_>) {
    let v = &panel::INVENTORY;
    let count = read(v.count);
    let symbol = StoreStatus::Input {
        count,
        lock: read(v.lock),
        incoming: read(v.incoming),
        tracked: read(v.tracked),
    }
    .project();
    let alert = ["", v.caution, v.warning][symbol.threat as usize];
    let status = symbol.caption([v.empty, v.ready, v.acquiring, v.selected]);
    img.text(
        v.x,
        v.y,
        v.size,
        GREEN,
        &format!("{}  {count:.0}  {status}", v.name),
    );
    stations(img, read(v.rack) as u32);
    img.line(
        [v.x - v.halfWidth, v.separator],
        [v.x + v.halfWidth, v.separator],
        2.,
        CYAN,
    );
    let b = &panel::BAR;
    for &(x, y, name, channel) in panel::METERS {
        let bar = ConditionBar::Input {
            reading: read(channel),
            full: b.full,
            width: b.width as f32,
        }
        .project();
        let pen = if bar.caution > 0. { AMBER } else { GREEN };
        img.text(x as f32 + b.width as f32 * 0.5, y as f32, b.size, pen, name);
        img.rect(x, y + b.offset, b.width, b.height, ink(b.background as u32));
        img.rect(x, y + b.offset, bar.extent as i32, b.height, pen);
    }
    img.text(v.x, v.alertY, v.alertSize, AMBER, alert);
}

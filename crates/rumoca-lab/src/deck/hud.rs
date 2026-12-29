use super::{
    Deck, Reader,
    drawing::{CLEAR, Image},
    instruments::{
        ApproachBars, HeadingMark, HeadingStrip, Horizon, NumberValue, PitchMark, StoreStatus,
        Velocity, VerticalMark, VerticalStrip,
    },
    panel::{self, HUD_INK as INK},
};

impl Deck {
    pub(super) fn draw_hud(&self, img: &mut Image, read: &Reader<'_>) {
        img.clear(CLEAR);
        if self.symbol == 0. {
            return;
        }
        compass(img, read, self.heading);
        tape(img, read, &panel::SPEEDSTRIP, self.speed);
        tape(img, read, &panel::HEIGHTSTRIP, self.altitude);
        for line in [&panel::MACHNUMBER, &panel::CLEARANCE, &panel::HOLD] {
            legend(img, read, line);
        }
        if !self.simple {
            ladder(img, read);
        }
        flight_path(img, read);
        guidance(img, read);
        panel::BRAKE.draw(img, read);
        let cue = &panel::CUE;
        if let Some(alert) = self.alert() {
            img.text(cue.x, cue.y, cue.alertSize, INK, alert);
        } else if self.armed {
            status(img, read, cue);
        }
    }
}

fn legend(img: &mut Image, read: &Reader<'_>, line: &panel::Legend) {
    if !line.visible.is_empty() && read(line.visible) <= 0. {
        return;
    }
    if line.signal.is_empty() {
        img.text(line.x, line.y, line.size, INK, line.prefix);
        return;
    }
    let value = NumberValue::Input {
        reading: read(line.signal),
        factor: 1.,
        divisor: line.divisor,
        period: 0.,
        unsigned: line.unsigned.into(),
    }
    .project()
    .value;
    let digits = line.places.clamp(0, 6) as usize;
    let text = format!("{}{value:.digits$}{}", line.prefix, line.suffix);
    img.text(line.x, line.y, line.size, INK, &text);
}

fn status(img: &mut Image, read: &Reader<'_>, cue: &panel::Status) {
    let count = read(cue.count);
    let symbol = StoreStatus::Input {
        count,
        lock: read(cue.lock),
        incoming: read(cue.incoming),
        tracked: 0.,
    }
    .project();
    let mode = if symbol.threat > 0. {
        cue.warning
    } else {
        symbol.caption([cue.empty, cue.ready, cue.acquiring, cue.selected])
    };
    let text = format!(
        "{mode}  {count:.0}{}  {:.0}{}",
        cue.primary,
        read(cue.rounds),
        cue.secondary
    );
    img.text(cue.x, cue.y, cue.size, INK, &text);
}

fn compass(img: &mut Image, read: &Reader<'_>, reference: Option<u32>) {
    let d = &panel::COMPASS;
    let heading = read(d.signal);
    let strip = HeadingStrip::Input {
        heading,
        reference: reference.unwrap_or_default() as f32,
        step: d.step,
        spacing: d.spacing,
        center: d.x,
        count: d.count as f32,
        margin: d.margin,
    }
    .project();
    for i in -d.count..=d.count {
        let mark = HeadingMark::Input {
            heading,
            step: d.step,
            spacing: d.spacing,
            center: d.x,
            index: i as f32,
            majorStep: d.majorStep,
            majorHeight: d.majorHeight,
            minorHeight: d.minorHeight,
        }
        .project();
        let x = mark.x;
        img.line([x, d.y], [x, d.y - mark.tick], d.stroke, INK);
        if mark.major > 0. {
            let label = format!("{:02}", mark.label as i32);
            img.text(x, d.y - d.labelOffset, d.labelSize, INK, &label);
        }
    }
    let top = d.y + d.boxOffset;
    img.frame(d.x - d.width / 2., top, d.width, d.height, INK);
    let label = format!("{:03}", strip.current as i32);
    img.text(d.x, top + d.height / 2., d.size, INK, &label);
    if reference.is_some() {
        let x = strip.referenceX;
        for sign in [-1., 1.] {
            img.line(
                [x, d.y],
                [x + sign * d.arrowWidth, d.y + d.arrowHeight],
                d.arrowStroke,
                INK,
            );
        }
    }
}

fn tape(img: &mut Image, read: &Reader<'_>, d: &panel::Scale, reference: Option<u32>) {
    let s = &panel::STRIPS;
    let strip = VerticalStrip::Input {
        reading: read(d.signal),
        numerator: d.numerator,
        denominator: d.denominator,
        step: d.step,
        spacing: d.spacing,
        reference: reference.unwrap_or_default() as f32,
        x: d.x,
        y: d.y,
        width: d.width,
        left: d.left.into(),
        count: d.count as f32,
        margin: s.margin,
        size: d.size,
        threshold: s.reduceAt,
        smallSize: s.reducedSize,
    }
    .project();
    for i in -d.count..=d.count {
        let mark = VerticalMark::Input {
            value: strip.value,
            step: d.step,
            spacing: d.spacing,
            index: i as f32,
            center: d.y,
            unsigned: d.unsigned.into(),
            height: d.height,
            inset: s.inset,
            clearance: s.labelClearance,
        }
        .project();
        if mark.visible > 0. {
            img.line(
                [d.x, mark.y],
                [d.x + strip.side * d.tick, mark.y],
                s.stroke,
                INK,
            );
        }
        if mark.label > 0. {
            img.text(
                strip.center + strip.side * s.labelOffset,
                mark.y,
                s.labelSize,
                INK,
                &format!("{:.0}", mark.mark),
            );
        }
    }
    img.frame(
        strip.center - d.width / 2.,
        d.y - d.height / 2.,
        d.width,
        d.height,
        INK,
    );
    img.text(
        strip.center,
        d.y,
        strip.font,
        INK,
        &format!("{:.0}", strip.value),
    );
    img.text(strip.center, d.title, s.titleSize, INK, d.caption);
    if reference.is_some() {
        let y = strip.referenceY;
        for sign in [-1., 1.] {
            img.line(
                [d.x, y],
                [d.x - strip.side * s.arrowWidth, y + sign * s.arrowHeight],
                s.arrowStroke,
                INK,
            );
        }
    }
}

fn ladder(img: &mut Image, read: &Reader<'_>) {
    let d = &panel::PITCHLADDER;
    let plane = Horizon {
        origin: [d.x, d.y],
        bank: read(d.bank),
        aspect: d.aspect,
    };
    let height = img.size()[1] as f32;
    let pitch = read(d.pitch);
    let horizon = read(d.horizon);
    let spacing = read(d.spacing);
    let clip = img.clip;
    img.clip = [d.left, d.top, d.right, d.bottom];
    for i in -d.count..=d.count {
        let m = PitchMark::Input {
            pitch,
            step: d.step,
            index: i as f32,
            height,
            horizon,
            spacing,
            extent: d.extent,
            span: d.span,
            gap: d.gap,
            hook: d.hook,
            dashes: d.dashes as f32,
            extra: d.extra,
            duty: d.duty,
        }
        .project();
        for side in [-1., 1.] {
            let point = |x, y| plane.point(side * x, y);
            if m.broken > 0. {
                for k in 0..d.dashes {
                    let x = d.gap + k as f32 * m.stride;
                    img.line(point(x, m.y), point(x + m.dash, m.y), d.stroke, INK);
                }
            } else {
                img.line(point(d.gap, m.y), point(m.outerX, m.y), d.stroke, INK);
            }
            if m.label > 0. {
                img.line(
                    point(m.outerX, m.y),
                    point(m.outerX, m.hookY),
                    d.hookStroke,
                    INK,
                );
                img.rotated(
                    point(d.label, m.y),
                    d.size,
                    INK,
                    &format!("{:.0}", m.label),
                    plane.rotation(),
                );
            }
        }
    }
    img.clip = clip;
}

fn flight_path(img: &mut Image, read: &Reader<'_>) {
    let path = &panel::VELOCITY;
    let [width, height] = img.size().map(|v| v as f32);
    let Velocity::Output { x, y, visible } = Velocity::Input {
        speed: read(path.speed),
        minimum: path.minimum,
        horizontal: read(path.horizontal),
        vertical: read(path.vertical),
        width,
        height,
    }
    .project();
    if visible <= 0. {
        return;
    }
    img.circle(x, y, path.radius, path.stroke, INK);
    for sign in [-1., 1.] {
        img.line(
            [x + sign * path.radius, y],
            [x + sign * path.wing, y],
            path.stroke,
            INK,
        );
    }
    img.line([x, y - path.radius], [x, y - path.fin], path.stroke, INK);
}

fn guidance(img: &mut Image, read: &Reader<'_>) {
    let d = &panel::GUIDANCE;
    let bars = ApproachBars::Input {
        x: d.x,
        y: d.y,
        span: d.span,
        lateral: read(d.lateral),
        vertical: read(d.vertical),
        horizontal: d.horizontal,
        downward: d.downward,
        localizer: read(d.localizer),
        glide: read(d.glide),
    }
    .project();
    bars.paint(img, d.stroke, INK);
    img.text(
        d.labelx,
        d.labely,
        d.size,
        INK,
        if bars.active > 0. { d.active } else { d.idle },
    );
}

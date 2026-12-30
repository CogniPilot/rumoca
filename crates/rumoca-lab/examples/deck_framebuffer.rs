//! Stream one simulated cockpit surface to a display without a scene or a GPU.
//! See the developer guide for the Cargo invocation and line protocol.
use rumoca_lab::deck::{self, Deck, Image, KEYS, SURFACES, Surface, helmet};
use std::collections::BTreeMap;
use std::error::Error;
use std::io::{self, BufRead, Write};

#[derive(Default)]
struct Sample<'a> {
    values: BTreeMap<&'a str, f32>,
    keys: Vec<usize>,
    distance: f32,
    contacts: Vec<helmet::Contact>,
}

fn parse(line: &str) -> Result<Sample<'_>, Box<dyn Error>> {
    let mut sample = Sample::default();
    for token in line.split_whitespace() {
        let (name, value) = token.split_once('=').ok_or("expected name=value")?;
        if name == "contact" {
            sample.contacts.push(contact(value)?);
            if sample.contacts.len() > helmet::CAPACITY {
                return Err("too many contacts".into());
            }
            continue;
        }
        if name == "press" {
            let id: usize = value.parse()?;
            if !(1..=KEYS).contains(&id) {
                return Err("button outside the panel".into());
            }
            sample.keys.push(id);
            continue;
        }
        let value: f32 = value.parse()?;
        if !value.is_finite() || name.is_empty() {
            return Err("expected a named finite value".into());
        }
        if name == "distance" {
            sample.distance = value;
        } else {
            sample.values.insert(name, value);
        }
    }
    Ok(sample)
}

fn contact(value: &str) -> Result<helmet::Contact, Box<dyn Error>> {
    let mut parts = value.split(',');
    let symbol = match parts.next() {
        Some("friendly") => helmet::Symbol::Friendly,
        Some("other") => helmet::Symbol::Other,
        Some("tracking") => helmet::Symbol::Tracking,
        Some("locked") => helmet::Symbol::Locked,
        _ => return Err("unknown contact symbol".into()),
    };
    let fields = parts
        .map(str::parse::<f32>)
        .collect::<Result<Vec<_>, _>>()?;
    let [x, y, w, distance_m] = fields.as_slice() else {
        return Err("expected contact=symbol,x,y,w,metres".into());
    };
    if *distance_m < 0. || !fields.iter().all(|f| f.is_finite()) {
        return Err("invalid contact projection or range".into());
    }
    Ok(helmet::Contact {
        clip: [*x, *y, *w],
        symbol,
        distance_m: *distance_m,
    })
}

fn draw_helmet(layout: &mut helmet::Overlay, image: &mut Image, sample: &Sample<'_>) {
    let get = |key: &str| sample.values.get(key).copied();
    let flight = get(helmet::SPEED)
        .zip(get(helmet::ALTITUDE))
        .map(|(v, h)| [v, h]);
    let view = helmet::View {
        size: image.size().map(|n| n as f32),
        dock: None,
        heading_deg: get("headHeading").unwrap_or_default(),
        look_deg: get("headOffset").unwrap_or_default(),
        flight,
    };
    image.clear([0; 4]);
    layout.update(view, &sample.contacts);
    layout.paint(image);
}

fn draw(deck: &mut Deck, surface: Surface, image: &mut Image, sample: &Sample<'_>) {
    let read = |name: &str| sample.values.get(name).copied().unwrap_or_default();
    deck.update(&read);
    for &button in &sample.keys {
        // This display-only example has no actuator or simulation command sink.
        let _ = deck.activate(button);
    }
    deck.render(surface, image, &read, sample.distance);
}

/// Composite straight alpha over black. The RGB565 stream is little-endian, with no row padding.
fn rgb565(image: &Image, target: &mut impl Write) -> io::Result<()> {
    let mut row = Vec::with_capacity(2 * image.size()[0]);
    for input in image.rgba.chunks_exact(4 * image.size()[0]) {
        row.clear();
        for pixel in input.chunks_exact(4) {
            let channel = |i: usize| (u16::from(pixel[i]) * u16::from(pixel[3]) + 127) / 255;
            let word = ((channel(0) >> 3) << 11) | ((channel(1) >> 2) << 5) | (channel(2) >> 3);
            row.extend_from_slice(&word.to_le_bytes());
        }
        target.write_all(&row)?;
    }
    Ok(())
}

fn main() -> Result<(), Box<dyn Error>> {
    let mut args = std::env::args().skip(1);
    let Some(name) = args.next() else {
        for surface in SURFACES {
            let [w, h] = surface.size();
            println!("{} {w}x{h}", surface.name());
        }
        let [w, h] = Surface::Hud.size();
        println!("Helmet {w}x{h}");
        return Ok(());
    };
    if name == "--keys" {
        for id in 1..=KEYS {
            println!("{id} {}", deck::description(id));
        }
        return Ok(());
    }
    let mut helmet = helmet::Overlay::default();
    let surface = if name == "Helmet" {
        Surface::Hud
    } else {
        SURFACES
            .into_iter()
            .find(|s| s.name() == name)
            .ok_or("unknown surface")?
    };
    let packed = match args.next().as_deref() {
        None | Some("rgba") => false,
        Some("rgb565") => true,
        _ => return Err("expected rgba or rgb565".into()),
    };
    let mut deck = Deck::default();
    let mut image = Image::new(surface.size());
    let mut out = io::BufWriter::new(io::stdout().lock());
    for line in io::stdin().lock().lines() {
        let line = line?;
        let sample = parse(&line)?;
        if name == "Helmet" {
            draw_helmet(&mut helmet, &mut image, &sample);
        } else {
            draw(&mut deck, surface, &mut image, &sample);
        }
        if packed {
            rgb565(&image, &mut out)?;
        } else {
            out.write_all(&image.rgba)?;
        }
        out.flush()?;
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn known_colors_and_alpha() {
        let mut image = Image::new([2, 2]);
        image.rgba.copy_from_slice(&[
            255, 0, 0, 255, 0, 255, 0, 255, 0, 0, 255, 255, 255, 255, 255, 0,
        ]);
        let mut bytes = vec![];
        rgb565(&image, &mut bytes).unwrap();
        assert_eq!(bytes, [0, 248, 224, 7, 31, 0, 0, 0]);
    }

    #[test]
    fn events_survive_frame_boundaries_but_readings_are_snapshots() {
        let mut d = Deck::default();
        let mut image = Image::new(Surface::Left.size());
        draw(
            &mut d,
            Surface::Left,
            &mut image,
            &parse("press=4 fuelRemaining=33").unwrap(),
        );
        let first = image.rgba.clone();
        draw(
            &mut d,
            Surface::Left,
            &mut image,
            &parse("fuelRemaining=33").unwrap(),
        );
        assert_eq!(first, image.rgba);
        draw(&mut d, Surface::Left, &mut image, &parse("").unwrap());
        assert_ne!(first, image.rgba);
        for input in ["press=0", "press=999", "altitudeMSL=nan", "=3", "invalid"] {
            assert!(parse(input).is_err());
        }
    }
}

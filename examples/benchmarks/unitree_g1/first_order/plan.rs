// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Materialize Rumoca.ReinforcementLearning.ReplayHistory as gather indices.
//! The external benchmark can consume the same schedules without a device callback.

mod address;

use std::{
    env, fs,
    io::{self, Write},
};

type Result<T> = std::result::Result<T, Box<dyn std::error::Error>>;

struct Layout {
    rows: i64,
    frames: i64,
    newest_first: bool,
}

impl Layout {
    fn lookup(&self, slot: i64, frame: i64, age: i64) -> Result<[i64; 3]> {
        let (step, read, lag) =
            address::apply(self.rows, self.frames, slot, frame, age, self.newest_first)
                .map_err(|e| format!("history address evaluation failed {e:?}"))?;
        let capacity = self.capacity();
        if !(0..capacity).contains(&step)
            || !(0..capacity).contains(&read)
            || !(0..self.frames).contains(&lag)
        {
            return Err("history schedule outside its storage".into());
        }
        Ok([step, read, lag])
    }

    fn capacity(&self) -> i64 {
        self.rows + self.frames - 1
    }

    fn tables(&self) -> Result<Vec<i64>> {
        let mut out = vec![
            self.rows,
            self.frames,
            self.capacity(),
            i64::from(self.newest_first),
        ];
        for slot in 0..self.capacity() {
            out.push(self.lookup(slot, 0, 0)?[0]);
        }
        // Separate wrap and reset to avoid a table cubic in the history length.
        for slot in 0..self.capacity() {
            for lag in 0..self.frames {
                let oldest = if self.newest_first {
                    self.frames - 1
                } else {
                    0
                };
                out.push(self.lookup(slot, oldest, lag)?[1]);
            }
        }
        for age in 0..self.frames {
            for frame in 0..self.frames {
                out.push(self.lookup(0, frame, age)?[2]);
            }
        }
        Ok(out)
    }
}

fn main() -> Result<()> {
    let mut args = env::args().skip(1);
    let mut file = io::BufWriter::new(fs::File::create(args.next().ok_or("missing output")?)?);
    let rows = args.next().ok_or("missing replay depth")?.parse::<i64>()?;
    if !(1..=1_000_000).contains(&rows) {
        return Err("invalid replay depth".into());
    }
    for field in args {
        let (frames, order) = field.split_once('/').ok_or("expected frame count/order")?;
        let frames: i64 = frames.parse()?;
        if !(1..=1024).contains(&frames) || (rows + 2 * frames) * (frames + 1) > 16_000_000 {
            return Err("invalid history extent".into());
        }
        let newest_first = match order {
            "asc" => false,
            "desc" => true,
            _ => return Err("invalid history order".into()),
        };
        for index in (Layout {
            rows,
            frames,
            newest_first,
        })
        .tables()?
        {
            file.write_all(&i32::try_from(index)?.to_le_bytes())?;
        }
    }
    file.flush()?;
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn histories_match_a_fully_materialized_fifo() -> Result<()> {
        for rows in [1, 3, 17] {
            for frames in [1, 4, 10, 96] {
                for newest_first in [false, true] {
                    let layout = Layout {
                        rows,
                        frames,
                        newest_first,
                    };
                    check(&layout)?;
                }
            }
        }
        Ok(())
    }

    fn check(layout: &Layout) -> Result<()> {
        let t = layout.tables()?;
        let [rows, frames, cap] = [t[0] as usize, t[1] as usize, t[2] as usize];
        let next = &t[4..4 + cap];
        let source = &t[4 + cap..];
        let lag = &source[frames * cap..];
        let mut ring = vec![0; cap];
        // Seed a partial episode with distinct prior values. No collector
        // steps before slot zero are live in the sampling FIFO.
        let mut history: Vec<_> = (1..=frames).rev().map(|n| 10_000 + n).collect();
        for col in 0..frames {
            let delta = lag[(frames - 1) * frames + col] as usize;
            let idx = if layout.newest_first {
                frames - 1 - col
            } else {
                col
            };
            ring[source[delta] as usize] = history[idx];
        }
        let mut fifo = vec![(0, 0, Vec::new()); rows];
        let (mut ep, mut slot) = (frames + 10, 0_usize);
        for i in 0..5 * cap {
            if i > 1 && i % (frames + 3) <= 1 {
                ep = 0;
                history.fill(i);
            } else if i != 0 {
                ep += 1;
                history.rotate_left(1);
                history[frames - 1] = i;
            }
            ring[slot] = history[frames - 1];
            let mut expected = history.clone();
            if layout.newest_first {
                expected.reverse();
            }
            fifo[i % rows] = (ep, slot, expected);
            for (age, start, row) in &fifo {
                for (column, &value) in row.iter().enumerate() {
                    let delta = lag[(*age).min(frames - 1) * frames + column] as usize;
                    assert_eq!(ring[source[start * frames + delta] as usize], value);
                }
            }
            slot = next[slot] as usize;
        }
        Ok(())
    }

    #[test]
    fn invalid_coordinates_are_never_used() {
        let layout = Layout {
            rows: 8,
            frames: 3,
            newest_first: true,
        };
        assert!(layout.lookup(10, 2, 0).is_err());
        assert!(layout.lookup(0, 3, 0).is_err());
        assert!(layout.lookup(0, 0, -1).is_err());
    }
}

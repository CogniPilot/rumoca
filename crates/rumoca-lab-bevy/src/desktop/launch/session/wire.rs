//! Typed transport for the large ordered numeric replies. Commands and
//! events are standard Rumoca JSON lines, including errors and null values.
use super::Port;
use rumoca_sim::{SessionCommand, SessionEvent};
use serde::{Deserialize, Serialize};
use std::io::{self, BufRead, Write};

#[derive(Deserialize)]
struct Response<'a> {
    event: &'a str,
    message: Option<String>,
    time: Option<f64>,
    values: Option<Vec<Option<f64>>>,
}

#[derive(Serialize)]
struct Inputs<'a> {
    command: &'static str,
    inputs: &'a [(String, f64)],
}

impl Port {
    pub(super) fn line(&mut self) -> io::Result<&str> {
        self.reply.clear();
        if self.reader.read_line(&mut self.reply)? == 0 {
            return Err(io::Error::other(
                "Rumoca stopped. Check the model and source roots.",
            ));
        }
        Ok(&self.reply)
    }

    pub(super) fn observe(&mut self) -> io::Result<(f64, Vec<Option<f64>>)> {
        decode(self.line()?)
    }

    pub(super) fn measuring(&self) -> bool {
        self.watch.as_ref().is_some_and(|watch| watch.enabled())
    }

    pub(super) fn step_command(&self, dt: f64) -> SessionCommand {
        if self.measuring() {
            SessionCommand::MeasureStep { dt }
        } else {
            SessionCommand::Step { dt }
        }
    }

    pub(super) fn read_step(&mut self) -> io::Result<()> {
        if self.measuring() {
            match serde_json::from_str::<SessionEvent>(self.line()?)? {
                SessionEvent::StepTiming { derivative_rhs, .. } => {
                    if let Some(watch) = &mut self.watch {
                        watch.completed_step(&derivative_rhs.samples_ns);
                    }
                }
                SessionEvent::Error { message, .. } => return Err(io::Error::other(message)),
                _ => return Err(io::Error::other("Missing derivative timing")),
            }
        } else {
            self.read("ok")?;
            if let Some(watch) = &mut self.watch {
                watch.completed_step(&[]);
            }
        }
        Ok(())
    }

    pub(super) fn exchange(
        &mut self,
        inputs: &[(String, f64)],
        step_and_read: &str,
    ) -> io::Result<()> {
        self.batch.clear();
        serde_json::to_writer(
            &mut self.batch,
            &Inputs {
                command: "set_inputs",
                inputs,
            },
        )?;
        self.batch.extend_from_slice(step_and_read.as_bytes());
        self.writer.write_all(&self.batch)
    }
}

fn decode(line: &str) -> io::Result<(f64, Vec<Option<f64>>)> {
    let r: Response<'_> = serde_json::from_str(line)?;
    if r.event != "values" {
        return Err(io::Error::other(
            r.message
                .unwrap_or_else(|| "Invalid simulation reply".into()),
        ));
    }
    Ok((
        r.time
            .ok_or_else(|| io::Error::other("Missing simulation time"))?,
        r.values
            .ok_or_else(|| io::Error::other("Missing session frame"))?,
    ))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn committed_values_retain_order_and_missing_slots() {
        let (t, row) = decode(r#"{"event":"values","time":1.25,"values":[1.5,null,0]}"#).unwrap();
        assert_eq!(t, 1.25);
        assert_eq!(row, [Some(1.5), None, Some(0.)]);
        assert!(decode(r#"{"event":"values","values":[1]}"#).is_err());
        assert!(decode(r#"{"event":"values","time":0}"#).is_err());
        assert_eq!(
            decode(r#"{"event":"error","message":"bad slot"}"#)
                .unwrap_err()
                .to_string(),
            "bad slot"
        );
    }
}

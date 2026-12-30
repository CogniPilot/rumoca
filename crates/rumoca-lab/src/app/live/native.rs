use super::{feed::{Command, Controls, Frame, Inbox}, pack::{Catalog, Entry}};
use crate::Player;
use sha2::{Digest, Sha256};
use std::{
    fs,
    path::{Path, PathBuf},
    sync::{Arc, mpsc::{self, Receiver, RecvTimeoutError, Sender}},
    time::{Duration, Instant},
};

#[derive(Clone)]
pub(super) struct Source(pub PathBuf);

impl Source {
    pub fn catalog(&self) -> Result<Catalog, Box<dyn std::error::Error>> {
        let path = self.0.join("index.json");
        let index = fs::read(&path).map_err(|err| format!("{}: {err}", path.display()))?;
        Ok(serde_json::from_slice(&index)?)
    }

    pub fn chart(&self, placement: &Entry, file: &'static str, inbox: Inbox) {
        if let Some(bytes) = self.load_chart(placement, file) {
            inbox.write().charts.push((file, bytes));
        }
    }

    fn load_chart(&self, placement: &Entry, file: &str) -> Option<Vec<u8>> {
        let library = self.0.parent()?.parent()?.join("library/models");
        let folder = format!("Worlds.{}.World", placement.world_id());
        fs::read(library.join(folder).join(file)).ok().or_else(|| {
            let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../modelica/packs");
            let (pack, _) = rumoca_core::split_first_top_level(&placement.world)?;
            fs::read(root.join(pack).join("Worlds").join(placement.world_id())
                .join("Resources/Visualization").join(file)).ok()
        })
    }

    pub fn connect(&self, catalog: Arc<Catalog>, index: usize, inbox: Inbox) -> Result<Connection, String> {
        let (tx, rx) = mpsc::channel();
        let directory = self.0.clone();
        std::thread::Builder::new().name("modelica".into()).stack_size(32 * 1024 * 1024)
            .spawn(move || {
                let result = open(&directory, &catalog.placements[index])
                    .and_then(|player| simulate(player, rx, &inbox));
                if let Err(error) = result { inbox.fail(error); }
            }).map_err(|e| e.to_string())?;
        Ok(Connection(tx))
    }
}

pub(super) struct Connection(Sender<Command>);

impl Connection {
    pub fn send(&self, command: Command) {
        let _ = self.0.send(command);
    }
}

fn open(directory: &Path, entry: &Entry) -> Result<Player, String> {
    let path = directory.join(format!("{}.rumsim", entry.sha256));
    let image = fs::read(&path).map_err(|e| format!("{}: {e}", path.display()))?;
    if image.len() != entry.bytes || format!("{:x}", Sha256::digest(&image)) != entry.sha256 {
        return Err("Damaged session image".into());
    }
    let entity = if entry.has_controls { &entry.entity } else { "" };
    Player::open(&image, entity, entry.preset, entry.links.len())
}

fn advance(player: &mut Player, inbox: &Inbox, dt: f64, speed: f64) -> Result<(), String> {
    let start = Instant::now();
    let poses = player.frame(dt)?;
    let solve = start.elapsed();
    let frame = Frame { poses, status: player.status(), time: player.time(), swept: player.swept_links() };
    let detail = player.instrument_detail();
    let motors = player.motor_detail();
    {
        let mut queue = inbox.write();
        if dt > 0. {
            queue.sample(solve, Duration::from_secs_f64(dt / speed));
        }
        queue.frame = Some(frame);
        queue.detail = Some(detail);
        queue.motors = Some(motors);
    }
    player.observe(dt, start.elapsed().as_secs_f64());
    Ok(())
}

fn simulate(mut player: Player, rx: Receiver<Command>, inbox: &Inbox) -> Result<(), String> {
    inbox.write().controls = Some(Controls { keys: player.keys(), shortcuts: player.shortcuts() });
    advance(&mut player, inbox, 0., 0.)?;
    let clock = Instant::now();
    let now = || clock.elapsed().as_secs_f64() * 1000.;
    let mut speed = 0.;
    loop {
        let dt = player.tick(now(), speed);
        if dt > 0. { advance(&mut player, inbox, dt, speed)?; }
        let wait = if speed == 0. { Duration::from_secs(60) }
            else { Duration::from_secs_f64(player.wait_ms(now()) / 1000.) };
        match rx.recv_timeout(wait) {
            Ok(Command::Key { code, down }) => player.key(code, down),
            Ok(Command::Speed { speed: rate }) => speed = rate,
            Ok(Command::Blur { .. }) => player.blur(),
            Ok(Command::Reset { .. }) => {
                player.tick(now(), 0.);
                player.key("Home".into(), true);
                player.key("Home".into(), false);
                advance(&mut player, inbox, 0., 0.)?;
            }
            Err(RecvTimeoutError::Timeout) => continue,
            Err(RecvTimeoutError::Disconnected) => return Ok(()),
        }
    }
}

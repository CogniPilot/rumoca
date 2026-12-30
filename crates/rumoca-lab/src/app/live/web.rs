use super::{feed::{Command, Controls, Frame, Inbox}, pack::{Catalog, Entry}};
use serde::{Deserialize, Serialize};
use std::{sync::Arc, time::Duration};
use wasm_bindgen::{JsCast, JsValue, closure::Closure};
use wasm_bindgen_futures::JsFuture;
use web_sys::{ErrorEvent, MessageEvent, Response, Worker, WorkerOptions, WorkerType};

#[derive(Clone)]
pub(super) struct Source;

async fn fetch(path: &str) -> Result<Response, String> {
    let window = web_sys::window().ok_or("No window")?;
    let response = JsFuture::from(window.fetch_with_str(path)).await
        .map_err(|_| format!("Cannot fetch {path}"))?.dyn_into::<Response>()
        .map_err(|_| "Missing browser response")?;
    if !response.ok() { return Err(format!("{path} returned {}", response.status())); }
    Ok(response)
}

pub(super) async fn catalog() -> Result<Catalog, String> {
    let index = fetch("../sessions/index.json").await?;
    let json = index.json().map_err(|_| "Missing session pack")?;
    let value = JsFuture::from(json).await.map_err(|_| "Invalid session pack")?;
    serde_wasm_bindgen::from_value(value).map_err(|e| e.to_string())
}

#[derive(Serialize)]
struct Start<'a> {
    entry: &'a Entry,
    version: &'a str,
}

#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct Packet {
    error: Option<String>,
    phase: Option<String>,
    info: Option<Controls>,
    detail: Option<String>,
    motors: Option<String>,
    time: f64,
    status: String,
    poses: Option<Vec<f64>>,
    swept: Vec<u32>,
    solve_ms: f64,
    budget_ms: f64,
}

fn handle(inbox: &Inbox, data: JsValue) {
    let data = match serde_wasm_bindgen::from_value::<Packet>(data) {
        Ok(packet) => packet,
        Err(error) => return inbox.fail(error.to_string()),
    };
    let mut queue = inbox.write();
    if data.error.is_some() { queue.error = data.error; }
    if data.phase.is_some() { queue.phase = data.phase; }
    if data.info.is_some() { queue.controls = data.info; }
    if data.detail.is_some() { queue.detail = data.detail; }
    if data.motors.is_some() { queue.motors = data.motors; }
    if let Some(poses) = data.poses {
        queue.frame = Some(Frame { poses, time: data.time, status: data.status, swept: data.swept });
        if data.budget_ms > 0. {
            queue.sample(Duration::from_secs_f64(data.solve_ms / 1000.),
                Duration::from_secs_f64(data.budget_ms / 1000.));
        }
    }
}

impl Source {
    pub fn chart(&self, entry: &Entry, file: &'static str, inbox: Inbox) {
        let path = format!("../../library/models/Worlds.{}.World/{}", entry.world_id(), file);
        wasm_bindgen_futures::spawn_local(async move {
            let Ok(response) = fetch(&path).await else { return };
            let Ok(promise) = response.array_buffer() else { return };
            if let Ok(bytes) = JsFuture::from(promise).await {
                inbox.write().charts.push((file, js_sys::Uint8Array::new(&bytes).to_vec()));
            }
        });
    }

    pub fn connect(&self, catalog: Arc<Catalog>, index: usize, inbox: Inbox) -> Result<Connection, String> {
        let options = WorkerOptions::new();
        options.set_type(WorkerType::Module);
        let worker = Worker::new_with_options("../placement-worker.mjs", &options)
            .map_err(|_| "Cannot start simulation worker")?;
        let receiver = inbox.clone();
        let message = Closure::new(move |event: MessageEvent| handle(&receiver, event.data()));
        let errors = inbox.clone();
        let error = Closure::new(move |event: ErrorEvent| errors.fail(event.message()));
        worker.set_onmessage(Some(message.as_ref().unchecked_ref()));
        worker.set_onerror(Some(error.as_ref().unchecked_ref()));
        let connection = Connection { worker, inbox, _message: message, _error: error };
        connection.post(&Start { entry: &catalog.placements[index], version: &catalog.version });
        Ok(connection)
    }
}

pub(super) struct Connection {
    worker: Worker,
    inbox: Inbox,
    _message: Closure<dyn FnMut(MessageEvent)>,
    _error: Closure<dyn FnMut(ErrorEvent)>,
}

impl Connection {
    fn post(&self, value: &impl Serialize) {
        let serializer = serde_wasm_bindgen::Serializer::new().serialize_maps_as_objects(true);
        match value.serialize(&serializer) {
            Ok(packet) if self.worker.post_message(&packet).is_ok() => (),
            _ => self.inbox.fail("Could not send command to simulation worker".into()),
        }
    }

    pub fn send(&self, command: Command) {
        self.post(&command);
    }
}

impl Drop for Connection {
    fn drop(&mut self) {
        self.worker.set_onmessage(None);
        self.worker.set_onerror(None);
        self.worker.terminate();
    }
}

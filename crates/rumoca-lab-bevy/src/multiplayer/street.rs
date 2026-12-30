//! One-way survey snapshots. Each observer receives only the newest text,
//! including when it joins a paused simulation.
use futures_util::{SinkExt, StreamExt};
use std::{io, net::SocketAddr, time::Duration};
use tokio::{
    net::{TcpListener, TcpStream},
    sync::watch,
    task::JoinSet,
    time::{Instant, MissedTickBehavior, interval_at, timeout},
};
use tokio_tungstenite::{
    accept_hdr_async_with_config, connect_async_with_config,
    tungstenite::{
        Message,
        handshake::server::{ErrorResponse, Request},
        protocol::WebSocketConfig,
    },
};

const LIMIT: usize = 4096;
const MAX_PEERS: usize = 32;
const IO_TIMEOUT: Duration = Duration::from_secs(5);
const HEARTBEAT: Duration = Duration::from_secs(10);
const RETRY: Duration = Duration::from_secs(1);

fn config() -> WebSocketConfig {
    WebSocketConfig::default()
        .read_buffer_size(LIMIT)
        .write_buffer_size(0)
        .max_frame_size(Some(LIMIT))
        .max_message_size(Some(LIMIT))
}

pub struct Publisher {
    address: SocketAddr,
    snapshots: watch::Sender<Option<String>>,
}

impl Publisher {
    pub fn bind(addr: SocketAddr) -> io::Result<Self> {
        let (snapshots, state) = watch::channel(None);
        let (ready, bound) = std::sync::mpsc::sync_channel(1);
        super::spawn_worker(async move {
            let listener = match TcpListener::bind(addr).await {
                Ok(listener) => listener,
                Err(error) => {
                    let _ = ready.send(Err(error));
                    return;
                }
            };
            if ready.send(listener.local_addr()).is_ok() {
                listen(listener, state).await;
            }
        })?;
        Ok(Self {
            address: bound.recv().map_err(io::Error::other)??,
            snapshots,
        })
    }

    pub fn address(&self) -> SocketAddr {
        self.address
    }

    /// Clear a stale snapshot if its replacement cannot be transmitted.
    pub fn send(&self, text: Option<String>) {
        let next = text.filter(|s| s.len() <= LIMIT && s != "null");
        self.snapshots.send_if_modified(|previous| {
            if *previous == next {
                return false;
            }
            *previous = next;
            true
        });
    }
}

async fn listen(listener: TcpListener, mut state: watch::Receiver<Option<String>>) {
    let mut peers = JoinSet::new();
    loop {
        tokio::select! {
            result = state.changed() => if result.is_err() { return; },
            _ = peers.join_next(), if !peers.is_empty() => {},
            accepted = listener.accept() => match accepted {
                Ok((stream, _)) if peers.len() < MAX_PEERS => {
                    peers.spawn(publish(stream, state.clone()));
                }
                Ok(_) => {}
                Err(_) => tokio::time::sleep(Duration::from_millis(100)).await,
            },
        }
    }
}

async fn publish(stream: TcpStream, mut state: watch::Receiver<Option<String>>) {
    let _ = stream.set_nodelay(true);
    let upgrade = accept_hdr_async_with_config(
        stream,
        |request: &Request, response| {
            if request
                .uri()
                .path_and_query()
                .is_some_and(|p| p.as_str() == "/traffic")
            {
                Ok(response)
            } else {
                let mut error = ErrorResponse::new(None);
                *error.status_mut() = http::StatusCode::NOT_FOUND;
                Err(error)
            }
        },
        Some(config()),
    );
    let Ok(Ok(mut socket)) = timeout(IO_TIMEOUT, upgrade).await else {
        return;
    };
    if state.borrow_and_update().is_some() {
        state.mark_changed();
    }
    let mut pulse = interval_at(Instant::now() + HEARTBEAT, HEARTBEAT);
    pulse.set_missed_tick_behavior(MissedTickBehavior::Skip);
    let mut pending = false;
    loop {
        let frame = tokio::select! {
            changed = state.changed() => {
                if changed.is_err() { return; }
                let value = state.borrow_and_update().clone();
                Message::text(value.unwrap_or_else(|| "null".into()))
            }
            _ = pulse.tick() => {
                if pending { return; }
                pending = true;
                Message::Ping(Default::default())
            }
            incoming = socket.next() => match incoming {
                Some(Ok(Message::Pong(_))) => { pending = false; continue; }
                Some(Ok(Message::Ping(_))) => continue,
                _ => return,
            }
        };
        if !matches!(timeout(IO_TIMEOUT, socket.send(frame)).await, Ok(Ok(()))) {
            return;
        }
    }
}

type Observation = (u64, Result<Option<String>, String>);

pub struct Subscriber {
    snapshots: watch::Receiver<Observation>,
}

impl Subscriber {
    pub fn connect(url: &str) -> io::Result<Self> {
        let invalid = || {
            io::Error::new(
                io::ErrorKind::InvalidInput,
                "Expected a ws:// or wss:// traffic URL without credentials or a fragment",
            )
        };
        let uri = url.parse::<http::Uri>().map_err(|_| invalid())?;
        if !matches!(uri.scheme_str(), Some("ws" | "wss"))
            || uri.host().is_none_or(str::is_empty)
            || uri.authority().is_some_and(|a| a.as_str().contains('@'))
            || url.contains('#')
        {
            return Err(invalid());
        }
        let (updates, snapshots) = watch::channel((0, Ok(None)));
        super::spawn_worker(async move {
            tokio::select! {
                biased;
                _ = updates.closed() => {}
                _ = follow(uri, &updates) => {}
            }
        })?;
        Ok(Self { snapshots })
    }

    /// Read the connection number and its snapshot together. The number advances
    /// on every successful handshake, even if the viewer slept through a retry.
    pub fn latest_with_connection(&self) -> (u64, Result<Option<String>, String>) {
        let observation = self.snapshots.borrow();
        if self.snapshots.has_changed().is_err() {
            return (observation.0, Err("Traffic stream stopped".into()));
        }
        observation.clone()
    }
}

async fn follow(uri: http::Uri, updates: &watch::Sender<Observation>) {
    loop {
        let error = match receive(&uri, updates).await {
            Ok(()) => "publisher closed the connection".into(),
            Err(reason) => reason,
        };
        updates.send_modify(|s| s.1 = Err(format!("Traffic stream disconnected: {error}")));
        tokio::time::sleep(RETRY).await;
    }
}

async fn receive(uri: &http::Uri, updates: &watch::Sender<Observation>) -> Result<(), String> {
    let connect = connect_async_with_config(uri, Some(config()), true);
    let (mut socket, _) = timeout(IO_TIMEOUT, connect)
        .await
        .map_err(|_| "connection timed out")?
        .map_err(|e| e.to_string())?;
    updates.send_modify(|s| *s = (s.0 + 1, Ok(None)));
    loop {
        let frame = timeout(HEARTBEAT * 3, socket.next())
            .await
            .map_err(|_| "no heartbeat")?
            .ok_or("end of stream")?
            .map_err(|e| e.to_string())?;
        match frame {
            Message::Text(text) => {
                updates
                    .send_modify(|s| s.1 = Ok((text.as_str() != "null").then(|| text.to_string())));
            }
            Message::Ping(_) | Message::Pong(_) => {}
            Message::Close(_) => return Ok(()),
            _ => return Err("expected a text snapshot".into()),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use tokio_tungstenite::{connect_async, tungstenite::Error};

    fn publisher() -> Publisher {
        Publisher::bind(([127, 0, 0, 1], 0).into()).unwrap()
    }

    async fn expect(subscriber: &Subscriber, text: Option<&str>) {
        let expected = Ok(text.map(String::from));
        let mut state = subscriber.snapshots.clone();
        timeout(IO_TIMEOUT, state.wait_for(|v| v.1 == expected))
            .await
            .unwrap()
            .unwrap();
        assert_eq!(subscriber.latest_with_connection().1, expected);
    }

    #[tokio::test]
    async fn late_join_and_invalidation_reach_every_observer() {
        let host = publisher();
        let url = format!("ws://{}/traffic", host.address());
        let first = Subscriber::connect(&url).unwrap();
        host.send(Some("first".into()));
        expect(&first, Some("first")).await;
        for i in 1..=100 {
            host.send(Some(i.to_string()));
        }
        let second = Subscriber::connect(&url).unwrap();
        expect(&second, Some("100")).await;
        expect(&first, Some("100")).await;
        host.send(None);
        expect(&first, None).await;
        expect(&second, None).await;
        drop(first);
        host.send(Some("resumed".into()));
        expect(&second, Some("resumed")).await;
        host.send(Some("x".repeat(LIMIT + 1)));
        expect(&second, None).await;
    }

    #[tokio::test]
    async fn reconnect_clears_previous_generation() {
        let host = publisher();
        let addr = host.address();
        host.send(Some("old".into()));
        let viewer = Subscriber::connect(&format!("ws://{addr}/traffic")).unwrap();
        expect(&viewer, Some("old")).await;
        let first = viewer.latest_with_connection();
        assert_eq!(first.0, 1);
        drop(host);
        let mut state = viewer.snapshots.clone();
        timeout(IO_TIMEOUT, state.wait_for(|v| v.1.is_err()))
            .await
            .unwrap()
            .unwrap();
        assert!(viewer.latest_with_connection().1.is_err());
        let replacement = Publisher::bind(addr).unwrap();
        expect(&viewer, None).await;
        replacement.send(Some("old".into()));
        expect(&viewer, Some("old")).await;
        let second = viewer.latest_with_connection();
        assert_eq!(second, (2, first.1));

        // The viewer may have been paused through both disconnect and rejoin.
        drop(replacement);
        timeout(IO_TIMEOUT, state.wait_for(|v| v.1.is_err()))
            .await
            .unwrap()
            .unwrap();
        let third = Publisher::bind(addr).unwrap();
        third.send(Some("new".into()));
        expect(&viewer, Some("new")).await;
        assert_eq!(viewer.latest_with_connection().0, 3);
    }

    #[tokio::test]
    async fn only_traffic_path_and_no_client_commands() {
        assert!(Subscriber::connect("http://localhost/traffic").is_err());
        assert!(Subscriber::connect("ws://user:password@localhost/traffic").is_err());
        assert!(Subscriber::connect("ws://localhost/traffic#anchor").is_err());
        let host = publisher();
        let addr = host.address();
        let wrong = connect_async(format!("ws://{addr}/other"));
        let result = timeout(IO_TIMEOUT, wrong).await.unwrap();
        assert!(matches!(result, Err(Error::Http(res)) if res.status() == 404));
        host.send(Some("paused".into()));
        let valid = connect_async(format!("ws://{addr}/traffic"));
        let (mut socket, _) = timeout(IO_TIMEOUT, valid).await.unwrap().unwrap();
        let first = timeout(IO_TIMEOUT, socket.next()).await.unwrap();
        assert!(matches!(first, Some(Ok(Message::Text(text))) if text.as_str() == "paused"));
        host.send(None);
        let cleared = timeout(IO_TIMEOUT, socket.next()).await.unwrap();
        assert!(matches!(cleared, Some(Ok(Message::Text(text))) if text.as_str() == "null"));
        socket.send(Message::text("write")).await.unwrap();
        let reply = timeout(IO_TIMEOUT, socket.next()).await.unwrap();
        assert!(matches!(reply, None | Some(Err(_) | Ok(Message::Close(_)))));
        assert!(host.snapshots.borrow().is_none());
    }
}

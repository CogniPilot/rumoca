use http::Uri;
use serde::Deserialize;
use std::{collections::BTreeMap, fs, io, sync::LazyLock};
use tryst::{join::JoinConfig, signal::Strategy};

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct Profile {
    pub protocol: String,
    pub entity: String,
    pub max_links: usize,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct Actions {
    pub app_id: String,
    pub hello: String,
    pub pose: String,
    pub period_ms: u64,
}

#[derive(Deserialize)]
pub(super) struct Defaults {
    pub rendered: Actions,
    pub rooms: BTreeMap<String, Profile>,
    #[serde(flatten)]
    pub network: Network,
}

pub(super) static DEFAULTS: LazyLock<Defaults> = LazyLock::new(|| {
    serde_json::from_str(include_str!(
        "../../../../packages/sim/viewer/fleet-defaults.json"
    ))
    .expect("valid viewer fleet defaults")
});

pub fn profile(world: &str) -> Option<&'static Profile> {
    DEFAULTS.rooms.get(world)
}

#[derive(Clone, Deserialize)]
#[serde(rename_all = "lowercase")]
enum Signaling {
    Nostr,
    Torrent,
}

#[derive(Clone, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct Network {
    #[serde(default = "nostr")]
    signaling: Signaling,
    pub(super) discovery_relays: Vec<String>,
    #[serde(default)]
    torrent_trackers: Vec<String>,
    pub(super) stun_servers: Vec<String>,
}

fn nostr() -> Signaling {
    Signaling::Nostr
}

fn endpoint(value: &str) -> bool {
    let Ok(uri) = value.parse::<Uri>() else {
        return false;
    };
    let Some(host) = uri.host() else { return false };
    let local = matches!(host, "127.0.0.1" | "localhost" | "[::1]");
    !host.is_empty()
        && !value.contains(['@', '?', '#'])
        && value.len() <= 512
        && (uri.scheme_str() == Some("wss") || local && uri.scheme_str() == Some("ws"))
}

impl Network {
    /// Same network-config.json as the web host. Explicit configuration never falls back to public endpoints.
    pub fn load(path: Option<&std::path::Path>) -> io::Result<Self> {
        match path {
            Some(file) => Self::parse(&fs::read(file)?),
            None => Ok(DEFAULTS.network.clone()),
        }
    }

    pub fn parse(bytes: &[u8]) -> io::Result<Self> {
        let network: Self = serde_json::from_slice(bytes)?;
        let sockets = network
            .discovery_relays
            .iter()
            .chain(&network.torrent_trackers);
        let valid = network.discovery_relays.len() <= 12
            && network.torrent_trackers.len() <= 8
            && network.stun_servers.len() <= 8
            && sockets.into_iter().all(|url| endpoint(url))
            && !network.signaling_relays().is_empty()
            && network.stun_servers.iter().all(|url| {
                url.len() <= 256 && url.starts_with("stun:") && !url.contains(['@', '/', '?', '#'])
            });
        if !valid {
            return Err(io::Error::other(
                "Check the multiplayer relays and STUN addresses",
            ));
        }
        Ok(network)
    }

    fn signaling_relays(&self) -> &[String] {
        match self.signaling {
            Signaling::Nostr => &self.discovery_relays,
            Signaling::Torrent => &self.torrent_trackers,
        }
    }

    pub(super) fn directory_topic(&self, world: &str) -> String {
        let kind = match self.signaling {
            Signaling::Nostr => "public",
            Signaling::Torrent => "tracker",
        };
        format!("{world}/ocean-web-{kind}-fleets-v1")
    }

    pub(super) fn room(&self, world: &str, fleet: u32) -> JoinConfig {
        let channel = if fleet == 1 {
            format!("{world}/regatta")
        } else {
            format!("{world}/regatta/fleet/{fleet}")
        };
        let strategy = match self.signaling {
            Signaling::Nostr => Strategy::Nostr,
            Signaling::Torrent => Strategy::Torrent,
        };
        let relays: Vec<_> = self.signaling_relays().iter().map(String::as_str).collect();
        let mut cfg = JoinConfig::new(strategy, &DEFAULTS.rendered.app_id, &channel, "", &relays);
        cfg.stun.clone_from(&self.stun_servers);
        cfg
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn scope_matches_browser() {
        let network = &DEFAULTS.network;
        assert_eq!(network.room("city", 1).room_id, "city/regatta");
        assert_eq!(network.room("city", 2).room_id, "city/regatta/fleet/2");
        assert_eq!(
            network.directory_topic("city"),
            "city/ocean-web-public-fleets-v1"
        );
        assert!(endpoint("ws://127.0.0.1:4567"));
        assert!(!endpoint("ws://example.com"));
        assert!(!endpoint("wss://user@host/"));
        assert!(network.discovery_relays.iter().all(|relay| endpoint(relay)));
    }
}

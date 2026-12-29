//! Static syntax for a standalone placement. The two wrappers differ: native
//! sessions append validated physics modifiers, saved files carry a site ID.
use serde_json::{Value, json};

const SPAWN: [&str; 4] = ["positionENU={", ",", ",", "},heading="];
const PATH: &str = r"[A-Za-z_]\w*(?:\.[A-Za-z_]\w*)*";
const SITE: &str = "[A-Za-z0-9-]*";
const NUMBER: &str = r"[+-]?\d+(?:\.\d*)?(?:[Ee][+-]?\d+)?";

// Keep prepared session identities and exported files byte-stable.
fn standalone(environment_gap: &str, spawn_gap: &str) -> [String; 4] {
    [
        format!(
            "Rumoca.Simulation.Robotics.Scenario({environment_gap}redeclare model Environment = "
        ),
        ",\n    redeclare model PlatformType = ".into(),
        format!(",{spawn_gap}system(spawn("),
        ")".into(),
    ]
}

pub(crate) fn native() -> String {
    let fields = standalone("", " ");
    format!(
        "pub const SCENARIO: ([&str; 4], &str) = ({fields:?}, \"))\");\n\
         pub const SPAWN: ([&str; 4], &str) = ({SPAWN:?}, \"\");\n"
    )
}

// Match only the emitted tokens. Permit whitespace at punctuation and
// require it between words, never inside a class path or a quoted site.
fn literal(text: &str) -> String {
    let mut out = String::new();
    let mut space = "";
    for c in text.chars() {
        if c.is_ascii_whitespace() {
            if space.is_empty() {
                space = r"\s+";
            }
            continue;
        }
        let punctuation = "(,)=;{}".contains(c);
        out.push_str(if punctuation { r"\s*" } else { space });
        if ".(){}".contains(c) {
            out.push('\\');
        }
        out.push(c);
        space = if punctuation { r"\s*" } else { "" };
    }
    out.push_str(space);
    out
}

// The fragments are also the format consumed by String.raw in the browser.
pub(crate) fn web() -> Value {
    let [base, platform, system, close] = standalone("\n    ", "\n    ");
    let [east, north, up, heading] = SPAWN;
    let header = format!("\n  extends {base}");
    let spawn = format!("{system}{east}");
    let prefix = ["model ", &header, &platform];
    let pose = [spawn.as_str(), north, up, heading];
    let tail = format!("{close};\n  parameter Boolean multiplayer = ");
    let site = ";\n  parameter String spawnPoint = \"";
    let end = "\";\nend ";
    let last = ";\n";
    let mut pattern = String::from("^");
    for (text, kind) in prefix.iter().zip([r"\w+", PATH, PATH]) {
        pattern.push_str(&format!("{}({kind})", literal(text)));
    }
    pattern.push_str("(?:");
    for text in pose {
        pattern.push_str(&format!("{}({NUMBER})", literal(text)));
    }
    let finish = format!("{close}{close}");
    pattern.push_str(literal(&finish).trim_end_matches(r"\s*"));
    pattern.push_str(")?");
    for (text, value) in [
        (tail.as_str(), "(true|false)"),
        (site, &format!("({SITE})")),
        (end, r"\1"),
        (last, "$"),
    ] {
        pattern.push_str(&literal(text));
        pattern.push_str(value);
    }
    let form = |parts: &[&str], ending: &str| {
        let mut raw = prefix.to_vec();
        raw.extend_from_slice(parts);
        raw.extend([ending, site, end, last]);
        json!({"raw":raw})
    };
    json!({"path": PATH, "site": SITE, "pattern": pattern,
        "placed":form(&pose,&format!("{finish}{tail}")), "plain":form(&[],&tail)})
}

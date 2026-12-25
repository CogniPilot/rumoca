//! `--jobs`, or else `RAYON_NUM_THREADS`, sizes the worker's one thread pool,
//! which parses the source root and compiles native code. Counted from outside, by thread name, in a daemon
//! that has already loaded its source root.
#![cfg(target_os = "linux")]

use rumoca_worker::ModelWorkerControlMessage;
use std::io::{BufRead, BufReader};
use std::path::PathBuf;
use std::process::{Child, Command, Stdio};

/// The spawned worker and its source root, both gone however the test ends.
struct Worker(Child, PathBuf);

impl Drop for Worker {
    fn drop(&mut self) {
        let _ = self.0.kill();
        let _ = self.0.wait();
        let _ = std::fs::remove_dir_all(&self.1);
    }
}

/// The pool threads of a daemon started with `options`, once it is ready. Its
/// environment asks for two.
fn pool_threads(options: &[&str]) -> usize {
    let name = format!(
        "rumoca-worker-pool{}-{}",
        options.concat(),
        std::process::id()
    );
    let root = std::env::temp_dir().join(name);
    std::fs::create_dir_all(&root).unwrap();
    std::fs::write(root.join("package.mo"), "package P\nend P;\n").unwrap();
    let mut worker = Worker(
        Command::new(env!("CARGO_BIN_EXE_rumoca-worker"))
            .arg("--source-root-path")
            .arg(&root)
            .args(options)
            .env("RAYON_NUM_THREADS", "2")
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::inherit())
            .spawn()
            .expect("spawn the worker"),
        root,
    );
    let mut line = String::new();
    BufReader::new(worker.0.stdout.take().unwrap())
        .read_line(&mut line)
        .expect("read the worker's first message");
    assert!(
        matches!(
            serde_json::from_str(&line),
            Ok(ModelWorkerControlMessage::Ready { .. })
        ),
        "expected Ready first, got {line:?}"
    );
    std::fs::read_dir(format!("/proc/{}/task", worker.0.id()))
        .expect("the worker's threads")
        .filter_map(|thread| std::fs::read_to_string(thread.ok()?.path().join("comm")).ok())
        .filter(|name| name.starts_with("rumoca-pool-"))
        .count()
}

#[test]
fn jobs_is_the_number_of_pool_threads() {
    assert_eq!(pool_threads(&["--jobs", "1"]), 1);
    assert_eq!(pool_threads(&["--jobs", "3"]), 3);
}

#[test]
fn without_jobs_the_environment_sets_the_number_of_pool_threads() {
    assert_eq!(pool_threads(&[]), 2);
}

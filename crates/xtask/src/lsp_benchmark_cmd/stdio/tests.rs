use super::{LspInbound, forward_lsp_messages, write_lsp_frame};
use serde_json::{Value, json};
use std::sync::mpsc;

#[test]
fn requests_and_notifications_preserve_frame_boundaries_and_optional_fields() {
    let mut wire = Vec::new();
    let params = json!({"text": "θ = 1"});
    write_lsp_frame(&mut wire, "textDocument/didChange", None, params.clone()).unwrap();
    write_lsp_frame(&mut wire, "shutdown", Some(7), Value::Null).unwrap();
    write_lsp_frame(&mut wire, "exit", None, Value::Null).unwrap();
    let (tx, rx) = mpsc::channel();
    forward_lsp_messages(wire.as_slice(), tx);
    for expected in [
        json!({"jsonrpc": "2.0", "method": "textDocument/didChange", "params": params}),
        json!({"jsonrpc": "2.0", "method": "shutdown", "id": 7}),
        json!({"jsonrpc": "2.0", "method": "exit"}),
    ] {
        let LspInbound::Json(message) = rx.recv().unwrap() else {
            panic!("lost frame for {expected}");
        };
        assert_eq!(message, expected);
    }
    assert!(matches!(rx.recv(), Ok(LspInbound::Closed)));
    assert!(rx.recv().is_err());
}

#[test]
fn read_error_stops_forwarding_before_the_next_frame() {
    let wire = b"Content-Length: 1\r\n\r\n!Content-Length: 2\r\n\r\n{}";
    let (tx, rx) = mpsc::channel();
    forward_lsp_messages(&wire[..], tx);
    let LspInbound::ReadError(detail) = rx.recv().unwrap() else {
        panic!("expected a terminal read error");
    };
    assert!(detail.contains("failed to decode LSP JSON body"));
    assert!(rx.recv().is_err());
}

#[test]
fn document_mutations_wait_for_their_own_diagnostics() -> anyhow::Result<()> {
    use super::{LspStdioClient, Url, read_lsp_frame};
    use std::process::{Command, Stdio};

    let uri = Url::parse("file:///active.mo")?;
    // Read the actual child pipe, without requiring an installed language server.
    const READER: &str = "RUMOCA_TEST_LSP_FRAME_READER";
    if std::env::var_os(READER).is_some() {
        let mut input = std::io::stdin().lock();
        for method in [
            "textDocument/didOpen",
            "textDocument/didChange",
            "textDocument/didSave",
        ] {
            let frame = read_lsp_frame(&mut input)?.expect("missing document notification");
            assert_eq!(frame["method"], method);
            assert_eq!(frame["params"]["textDocument"]["uri"], uri.as_str());
            assert!(frame.get("id").is_none());
        }
        assert!(read_lsp_frame(&mut input)?.is_none());
        println!("received all three notifications");
        return Ok(());
    }

    let child = Command::new(std::env::current_exe()?)
        .args([
            "--exact",
            "--nocapture",
            "lsp_benchmark_cmd::stdio::tests::document_mutations_wait_for_their_own_diagnostics",
        ])
        .env(READER, "1")
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .spawn()?;
    let (tx, inbound) = mpsc::channel();
    let mut client = LspStdioClient {
        child,
        inbound,
        completion_progress_path: None,
        next_id: 1,
    };
    for (ordinal, version) in [1, 2, 2].into_iter().enumerate() {
        for stale in [json!(version - 1), json!("2"), Value::Null] {
            tx.send(LspInbound::Json(json!({
                "method":"textDocument/publishDiagnostics",
                "params":{"uri":uri, "version":stale, "diagnostics":[]}
            })))?;
        }
        tx.send(LspInbound::Json(json!({
            "method":"textDocument/publishDiagnostics",
            "params":{"uri":uri, "diagnostics":[]}
        })))?;
        tx.send(LspInbound::Json(json!({
            "method":"textDocument/publishDiagnostics",
            "params":{"uri":uri, "version":version, "diagnostics":{}}
        })))?;
        for (method, path) in [
            ("window/logMessage", uri.as_str()),
            ("textDocument/publishDiagnostics", "file:///other.mo"),
            ("textDocument/publishDiagnostics", uri.as_str()),
        ] {
            tx.send(LspInbound::Json(
                json!({"method":method, "params":{"uri":path, "version":version, "diagnostics":[], "ordinal":ordinal}}),
            ))?;
        }
    }
    drop(tx);
    let (_, open) = client.open_and_wait(&uri, "model A end A;")?;
    let (_, change) = client.change_and_wait(&uri, 2, "model B end B;")?;
    let (_, save) = client.save_and_wait(&uri, 2, "model B end B;")?;
    for (ordinal, (diagnostics, version)) in
        [(open, 1), (change, 2), (save, 2)].into_iter().enumerate()
    {
        assert_eq!(diagnostics["params"]["ordinal"], ordinal);
        assert_eq!(diagnostics["method"], "textDocument/publishDiagnostics");
        assert_eq!(diagnostics["params"]["uri"], uri.as_str());
        assert_eq!(diagnostics["params"]["version"], version);
    }
    drop(client.child.stdin.take());
    super::wait_for_exit(&mut client.child, super::SHUTDOWN_TIMEOUT)?;
    let mut report = String::new();
    std::io::Read::read_to_string(&mut client.child.stdout.take().unwrap(), &mut report)?;
    assert!(
        report.contains("received all three notifications"),
        "{report}"
    );
    Ok(())
}

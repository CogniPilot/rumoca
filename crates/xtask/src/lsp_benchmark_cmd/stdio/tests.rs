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

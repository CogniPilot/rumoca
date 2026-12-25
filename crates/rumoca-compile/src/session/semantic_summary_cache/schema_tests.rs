use super::*;

#[test]
fn source_root_primary_rejects_pre_complete_resolution_schema() {
    let temp = tempfile::tempdir().expect("tempdir");
    let dir = CacheFamily::SemanticSummaries.dir(temp.path());
    let path = dir.entry_path("key");
    let docs = Vec::new();
    let summary = SourceRootSemanticSummary::from_documents(&docs);
    write_summary_cache(&dir, "root", temp.path(), "key", &summary).expect("write current summary");
    let mut payload = read_summary_payload(File::open(&path).expect("open summary"))
        .expect("read current summary");
    assert!(summary_from_payload(payload.clone(), "root", "key", &docs).is_some());
    payload.manifest.schema_version = 10;
    assert!(
        summary_from_payload(payload, "root", "key", &docs).is_none(),
        "old summaries may certify incomplete dependency graphs"
    );
}

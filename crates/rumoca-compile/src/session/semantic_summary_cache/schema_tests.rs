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
    // 10 predates complete resolution, 13 lacks source placement and
    // 14 cannot certify the enclosing clauses and equation dependencies.
    for old in [10, 13, 14] {
        payload.manifest.schema_version = old;
        assert!(
            summary_from_payload(payload.clone(), "root", "key", &docs).is_none(),
            "schema {old} may certify incomplete dependency graphs"
        );
    }
}

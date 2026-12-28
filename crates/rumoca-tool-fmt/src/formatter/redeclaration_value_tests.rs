//! A redeclaration's value (`redeclare R2 r = R2(a = 7)`, MLS §7.3) is kept
//! apart from its arguments in the syntax tree; formatting keeps it whole.

use super::*;
use crate::format_options::FormatProfile;

const SOURCE: &str = "model C\n  extends Base(redeclare R2 r = R2(a = 7), redeclare R2 s(b = 1) = R2(a = 8));\nend C;";

#[test]
fn formatting_keeps_a_redeclaration_s_value() {
    for options in [
        FormatOptions::default(),
        FormatOptions::for_profile(FormatProfile::Canonical),
    ] {
        let formatted = format(SOURCE, &options).expect("format");
        let compact: String = formatted.split_whitespace().collect();
        assert!(compact.contains("redeclareR2r=R2(a=7)"), "{formatted}");
        assert!(compact.contains("redeclareR2s(b=1)=R2(a=8)"), "{formatted}");
        assert_eq!(format(&formatted, &options).expect("format"), formatted);
    }
}

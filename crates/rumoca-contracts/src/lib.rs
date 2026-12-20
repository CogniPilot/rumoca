//! MLS Contract Testing Framework for the Rumoca Compiler.
//!
//! This crate provides infrastructure for testing compliance with the
//! Modelica Language Specification (MLS) based on SPEC_0022.
//!
//! # Overview
//!
//! SPEC_0022 defines 473 contracts across 18 categories. This framework:
//! - Registers all contracts with metadata
//! - Provides test infrastructure and macros
//! - Tracks compliance status
//! - Generates compliance reports
//!
//! # Usage
//!
//! ```rust,ignore
//! use rumoca_contracts::{contract_test, ContractStatus};
//!
//! contract_test!(LEX_001, "ASCII identifiers", {
//!     // Test that identifiers are restricted to ASCII
//!     let result = parse("model Tëst end Tëst;");
//!     assert!(result.is_err());
//! });
//! ```

pub mod registry;
pub mod report;
pub mod runner;
pub mod test_support;
use std::sync::OnceLock;

// Re-export main types
pub use registry::formal::{
    EnforcementStatus, FormalStatement, FormalStatementError, MlsEdition, PinPolarity, QuoteKind,
    StatementPin, StatementTier, load_all_formal_statements, parse_formal_statements,
};
pub use registry::{Contract, ContractCategory, ContractId, ContractRegistry, ContractStatus};
pub use report::ComplianceReport;
pub use runner::{ContractResult, TestRunner};

/// Contract IDs currently backed by explicit workspace tests.
///
/// This list is intentionally strict and is validated by
/// `tests/integration/contract_coverage.rs` so registry status and test coverage stay aligned.
pub const IMPLEMENTED_CONTRACT_IDS: &[&str] = &[
    "ALG-001",
    "ALG-002",
    "ALG-003",
    "ALG-004",
    "ALG-005",
    "ALG-006",
    "ALG-007",
    "ALG-008",
    "ALG-009",
    "ALG-010",
    "ALG-011",
    "ALG-012",
    "ALG-013",
    "ALG-014",
    "ALG-016",
    "ALG-017",
    "ALG-018",
    "ALG-019",
    "ALG-020",
    "ANN-001",
    "ANN-003",
    "ANN-008",
    "ANN-009",
    "ANN-010",
    "ANN-013",
    "ANN-014",
    "ANN-017",
    "ARR-001",
    "ARR-002",
    "ARR-003",
    "ARR-005",
    "ARR-006",
    "ARR-007",
    "ARR-008",
    "ARR-009",
    "ARR-010",
    "ARR-011",
    "ARR-012",
    "ARR-013",
    "ARR-014",
    "ARR-015",
    "ARR-016",
    "ARR-017",
    "ARR-018",
    "ARR-019",
    "ARR-020",
    "ARR-021",
    "ARR-022",
    "ARR-023",
    "ARR-025",
    "ARR-026",
    "ARR-027",
    "ARR-028",
    "ARR-029",
    "ARR-030",
    "ARR-031",
    "ARR-033",
    "ARR-034",
    "ARR-035",
    "ARR-036",
    "ARR-037",
    "ARR-038",
    "ARR-039",
    "ARR-040",
    "ARR-041",
    "ARR-042",
    "ARR-043",
    "ARR-044",
    "ARR-045",
    "ARR-046",
    "ARR-047",
    "ARR-048",
    "CLK-001",
    "CLK-002",
    "CLK-003",
    "CLK-004",
    "CLK-005",
    "CLK-006",
    "CLK-007",
    "CLK-008",
    "CLK-009",
    "CLK-010",
    "CLK-011",
    "CLK-012",
    "CLK-013",
    "CLK-014",
    "CLK-015",
    "CLK-016",
    "CLK-017",
    "CLK-018",
    "CLK-019",
    "CLK-020",
    "CONN-001",
    "CONN-002",
    "CONN-003",
    "CONN-004",
    "CONN-005",
    "CONN-006",
    "CONN-007",
    "CONN-008",
    "CONN-009",
    "CONN-010",
    "CONN-011",
    "CONN-013",
    "CONN-014",
    "CONN-015",
    "CONN-016",
    "CONN-017",
    "CONN-018",
    "CONN-019",
    "CONN-020",
    "CONN-022",
    "CONN-023",
    "CONN-024",
    "CONN-025",
    "CONN-026",
    "CONN-027",
    "CONN-028",
    "CONN-029",
    "CONN-030",
    "DECL-001",
    "DECL-002",
    "DECL-003",
    "DECL-004",
    "DECL-005",
    "DECL-006",
    "DECL-007",
    "DECL-008",
    "DECL-009",
    "DECL-010",
    "DECL-011",
    "DECL-012",
    "DECL-013",
    "DECL-014",
    "DECL-015",
    "DECL-016",
    "DECL-017",
    "DECL-018",
    "DECL-019",
    "DECL-020",
    "DECL-022",
    "DECL-023",
    "DECL-024",
    "DECL-025",
    "DECL-026",
    "DECL-027",
    "DECL-028",
    "DECL-029",
    "DECL-030",
    "DECL-031",
    "DECL-032",
    "DECL-033",
    "DECL-034",
    "DECL-036",
    "DECL-037",
    "EQN-001",
    "EQN-002",
    "EQN-003",
    "EQN-004",
    "EQN-005",
    "EQN-006",
    "EQN-007",
    "EQN-008",
    "EQN-009",
    "EQN-010",
    "EQN-011",
    "EQN-012",
    "EQN-013",
    "EQN-014",
    "EQN-015",
    "EQN-016",
    "EQN-017",
    "EQN-018",
    "EQN-019",
    "EQN-020",
    "EQN-021",
    "EQN-022",
    "EQN-023",
    "EQN-024",
    "EQN-025",
    "EQN-026",
    "EQN-027",
    "EQN-028",
    "EQN-029",
    "EQN-030",
    "EQN-031",
    "EQN-032",
    "EQN-033",
    "EQN-034",
    "EQN-035",
    "EQN-036",
    "EQN-037",
    "EQN-038",
    "EQN-039",
    "EQN-040",
    "EQN-041",
    "EXPR-001",
    "EXPR-002",
    "EXPR-003",
    "EXPR-004",
    "EXPR-005",
    "EXPR-006",
    "EXPR-007",
    "EXPR-008",
    "EXPR-009",
    "EXPR-010",
    "EXPR-011",
    "EXPR-012",
    "EXPR-013",
    "EXPR-014",
    "EXPR-015",
    "EXPR-016",
    "EXPR-017",
    "EXPR-018",
    "EXPR-019",
    "EXPR-021",
    "EXPR-022",
    "EXPR-023",
    "EXPR-024",
    "EXPR-025",
    "EXPR-026",
    "EXPR-027",
    "EXPR-028",
    "EXPR-029",
    "EXPR-030",
    "EXPR-031",
    "EXPR-032",
    "EXPR-033",
    "EXPR-034",
    "EXPR-035",
    "EXPR-036",
    "EXPR-037",
    "EXPR-038",
    "EXPR-039",
    "EXPR-041",
    "EXPR-042",
    "FUNC-001",
    "FUNC-002",
    "FUNC-003",
    "FUNC-004",
    "FUNC-006",
    "FUNC-007",
    "FUNC-008",
    "FUNC-010",
    "FUNC-011",
    "FUNC-012",
    "FUNC-013",
    "FUNC-014",
    "FUNC-015",
    "FUNC-016",
    "FUNC-017",
    "FUNC-018",
    "FUNC-019",
    "FUNC-020",
    "FUNC-021",
    "FUNC-022",
    "FUNC-023",
    "FUNC-026",
    "FUNC-027",
    "FUNC-030",
    "FUNC-031",
    "FUNC-032",
    "FUNC-033",
    "FUNC-034",
    "FUNC-036",
    "FUNC-037",
    "FUNC-039",
    "FUNC-040",
    "FUNC-041",
    "FUNC-042",
    "FUNC-043",
    "FUNC-045",
    "INST-001",
    "INST-002",
    "INST-003",
    "INST-004",
    "INST-006",
    "INST-007",
    "INST-008",
    "INST-009",
    "INST-010",
    "INST-011",
    "INST-012",
    "INST-013",
    "INST-014",
    "INST-016",
    "INST-017",
    "INST-018",
    "INST-019",
    "INST-020",
    "INST-021",
    "INST-022",
    "INST-023",
    "INST-024",
    "INST-025",
    "INST-026",
    "INST-027",
    "INST-028",
    "INST-029",
    "INST-030",
    "INST-031",
    "INST-032",
    "INST-033",
    "INST-034",
    "INST-035",
    "INST-036",
    "INST-037",
    "INST-038",
    "INST-039",
    "INST-040",
    "INST-041",
    "INST-042",
    "INST-043",
    "INST-047",
    "INST-048",
    "INST-049",
    "INST-050",
    "INST-053",
    "INST-054",
    "INST-055",
    "INST-056",
    "INST-057",
    "INST-058",
    "INST-059",
    "LEX-001",
    "LEX-002",
    "LEX-003",
    "LEX-004",
    "LEX-005",
    "LEX-006",
    "LEX-007",
    "LEX-008",
    "LEX-009",
    "LEX-010",
    "LEX-011",
    "LEX-012",
    "LEX-013",
    "OPREC-001",
    "OPREC-002",
    "OPREC-003",
    "OPREC-004",
    "OPREC-005",
    "OPREC-006",
    "OPREC-007",
    "OPREC-008",
    "OPREC-009",
    "OPREC-010",
    "OPREC-011",
    "OPREC-012",
    "PKG-001",
    "PKG-002",
    "PKG-003",
    "PKG-004",
    "PKG-005",
    "PKG-006",
    "PKG-007",
    "PKG-008",
    "PKG-009",
    "PKG-010",
    "PKG-011",
    "PKG-012",
    "PKG-013",
    "SIM-001",
    "SIM-002",
    "SIM-003",
    "SIM-004",
    "SIM-005",
    "SIM-006",
    "SIM-007",
    "SIM-008",
    "SIM-009",
    "STRM-001",
    "STRM-002",
    "STRM-003",
    "STRM-004",
    "STRM-005",
    "STRM-006",
    "STRM-007",
    "STRM-008",
    "STRM-009",
    "STRM-010",
    "STRM-011",
    "STRM-012",
    "STRM-013",
    "TYPE-001",
    "TYPE-004",
    "TYPE-005",
    "TYPE-006",
    "TYPE-007",
    "TYPE-008",
    "TYPE-009",
    "TYPE-010",
    "TYPE-011",
    "TYPE-012",
    "TYPE-013",
    "TYPE-014",
    "TYPE-016",
    "TYPE-017",
    "TYPE-018",
    "TYPE-019",
    "TYPE-020",
    "TYPE-021",
    "TYPE-024",
    "TYPE-025",
    "TYPE-026",
    "TYPE-027",
    "TYPE-028",
    "TYPE-029",
    "TYPE-030",
    "TYPE-031",
    "TYPE-032",
    "TYPE-033",
    "TYPE-034",
    "TYPE-035",
    "TYPE-036",
    "UNIT-001",
    "UNIT-002",
    "UNIT-003",
    "UNIT-004",
    "UNIT-005",
    "UNIT-006",
    "UNIT-007",
    "UNIT-008",
    "UNIT-009",
];

static FORMAL_STATEMENTS: OnceLock<Vec<FormalStatement>> = OnceLock::new();

/// The formal-statement registry: which formal statement justifies each pinned
/// behavior, and whether it is spec-sourced or oracle-implied.
///
/// See [`registry::formal`] for the tiers and how rows are added. The table is
/// parsed once per process; a malformed row panics on first access, because it
/// ships inside the binary.
pub fn formal_statements() -> &'static [FormalStatement] {
    FORMAL_STATEMENTS.get_or_init(load_all_formal_statements)
}

static REGISTRY_TEMPLATE: OnceLock<ContractRegistry> = OnceLock::new();

fn build_registry() -> ContractRegistry {
    ContractRegistry::from_contracts(registry::load_all_contracts())
}

/// Get a shared read-only registry template.
///
/// The template is built once per process and reused by [`create_registry`].
pub fn registry_template() -> &'static ContractRegistry {
    REGISTRY_TEMPLATE.get_or_init(build_registry)
}

/// Create the global contract registry with all MLS contracts.
pub fn create_registry() -> ContractRegistry {
    registry_template().clone()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_registry_has_all_contracts() {
        let registry = create_registry();
        // SPEC_0022 defines 473 contracts
        assert_eq!(
            registry.len(),
            473,
            "Expected 473 contracts, got {}",
            registry.len()
        );
    }

    #[test]
    fn test_registry_categories() {
        let registry = create_registry();

        // Verify counts per category match SPEC_0022
        assert_eq!(registry.by_category(ContractCategory::Lexical).count(), 13);
        assert_eq!(
            registry.by_category(ContractCategory::Declaration).count(),
            37
        );
        assert_eq!(
            registry
                .by_category(ContractCategory::Instantiation)
                .count(),
            59
        );
        assert_eq!(
            registry.by_category(ContractCategory::Expression).count(),
            42
        );
        assert_eq!(registry.by_category(ContractCategory::Equation).count(), 41);
        assert_eq!(
            registry.by_category(ContractCategory::Algorithm).count(),
            20
        );
        assert_eq!(
            registry.by_category(ContractCategory::Connection).count(),
            30
        );
        assert_eq!(registry.by_category(ContractCategory::Function).count(), 45);
        assert_eq!(registry.by_category(ContractCategory::Type).count(), 36);
        assert_eq!(registry.by_category(ContractCategory::Array).count(), 48);
        assert_eq!(registry.by_category(ContractCategory::Package).count(), 13);
        assert_eq!(
            registry
                .by_category(ContractCategory::OperatorRecord)
                .count(),
            12
        );
        assert_eq!(
            registry.by_category(ContractCategory::Simulation).count(),
            10
        );
        assert_eq!(registry.by_category(ContractCategory::Clock).count(), 20);
        assert_eq!(registry.by_category(ContractCategory::Stream).count(), 13);
        assert_eq!(
            registry.by_category(ContractCategory::StateMachine).count(),
            8
        );
        assert_eq!(
            registry.by_category(ContractCategory::Annotation).count(),
            17
        );
        assert_eq!(registry.by_category(ContractCategory::Unit).count(), 9);
    }

    #[test]
    fn test_registry_implemented_contract_count() {
        let registry = create_registry();
        assert_eq!(
            registry.by_status(ContractStatus::Implemented).count(),
            IMPLEMENTED_CONTRACT_IDS.len()
        );
    }

    #[test]
    fn test_implemented_list_matches_registry_status_set() {
        use std::collections::BTreeSet;
        let registry = create_registry();
        let implemented_registry: BTreeSet<String> = registry
            .by_status(ContractStatus::Implemented)
            .map(|c| c.id.to_string())
            .collect();
        let implemented_const: BTreeSet<String> = IMPLEMENTED_CONTRACT_IDS
            .iter()
            .map(|id| id.to_string())
            .collect();
        assert_eq!(
            implemented_registry, implemented_const,
            "Static registry table Implemented statuses must match IMPLEMENTED_CONTRACT_IDS"
        );
    }

    #[test]
    fn test_create_registry_returns_isolated_clone() {
        let mut first = create_registry();
        first.set_status("LEX-001", ContractStatus::Deferred);
        let second = create_registry();
        assert_eq!(
            second.get("LEX-001").map(|c| c.status),
            Some(ContractStatus::Implemented)
        );
    }

    #[test]
    fn test_registry_template_singleton_address() {
        let a = registry_template() as *const ContractRegistry;
        let b = registry_template() as *const ContractRegistry;
        assert_eq!(a, b, "template should be initialized once");
    }
}

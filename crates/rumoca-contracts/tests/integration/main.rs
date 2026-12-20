//! Every integration test of this crate, built as one binary so the
//! test build links the crate's dependency graph once.

mod alg_contracts;
mod ann_contracts;
mod arr_contracts;
mod clk_contracts;
mod conn_contracts;
mod contract_coverage;
mod decl_contracts;
mod eqn_contracts;
mod expr_contracts;
mod formal_statement_invariants;
mod func_contracts;
mod inst_contracts;
mod inst_extends_contracts;
mod inst_lookup_contracts;
mod lex_contracts;
mod oprec_contracts;
mod pkg_contracts;
mod registry_invariants;
mod sim_contracts;
mod sm_contracts;
mod strm_contracts;
mod support;
mod type_contracts;
mod unit_contracts;

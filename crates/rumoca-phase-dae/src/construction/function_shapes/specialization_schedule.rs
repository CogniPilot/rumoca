//! Discovery order of value-proven function specializations.
//!
//! A specialization's certificate (its shapes and settled input values) is
//! minted before its body is walked. A declaration sized by a function result
//! may wait for the callee's certificate. Resolve those dependencies on an
//! explicit stack before walking any of the bodies. Bodies are
//! walked depth first, as a call nests, up to `INLINE_BODY_DEPTH` levels below
//! the point that started the walk; a deeper body waits in a pending list that
//! the walk's root drains before it returns. The root is a model-scope call, a
//! derivative target, or a run-time conditional arm that rolls back as a unit,
//! so every body a root reaches is discovered, and its errors raised, before
//! that root completes. Native stack use is bounded by `INLINE_BODY_DEPTH`
//! body walks (times the nesting of run-time arms), never by the length of a
//! value-keyed recursion chain, which `SPECIALIZATION_DEPTH_LIMIT` bounds on
//! its own.

use super::*;
use certificate::CertificateError;

/// Function bodies walked on the native stack below one root before deeper
/// bodies are queued. Shallow call trees keep depth-first discovery order.
const INLINE_BODY_DEPTH: usize = 8;

/// A minted specialization whose body is still to be walked.
pub(super) struct PendingBody {
    index: usize,
}

struct PendingCertificate {
    key: FunctionSpecializationKey,
    span: Span,
    dependencies: Vec<usize>,
}

impl ShapeAnalyzer<'_> {
    pub(super) fn ensure_specialization(
        &mut self,
        key: FunctionSpecializationKey,
        call_span: Span,
    ) -> Result<usize, ToDaeError> {
        let caller = self.active_specializations.last().copied();
        if let Some(index) = self.analysis.certificate_by_key.get(&key).copied() {
            self.record_dependency(caller, index);
            return Ok(index);
        }
        let depth = caller.map_or(0, |caller| self.chain_depths[caller]);
        let mark = self.pending_bodies.len();
        let index = self.mint_certificates(key, call_span, depth)?;
        self.record_dependency(caller, index);

        let root = self.active_specializations.len() == self.inline_base;
        if self.active_specializations.len() - self.inline_base >= INLINE_BODY_DEPTH {
            self.pending_bodies.push(PendingBody { index });
            return Ok(index);
        }
        self.discover_body(index)?;
        if root {
            self.drain_pending_bodies(mark)?;
        }
        Ok(index)
    }

    fn mint_certificates(
        &mut self,
        key: FunctionSpecializationKey,
        span: Span,
        depth: usize,
    ) -> Result<usize, ToDaeError> {
        let mut frame = PendingCertificate {
            key,
            span,
            dependencies: Vec::new(),
        };
        let mut ancestors = Vec::<PendingCertificate>::new();
        loop {
            let activation_depth = depth + ancestors.len() + 1;
            if activation_depth > SPECIALIZATION_DEPTH_LIMIT {
                return Err(specialization_depth_error(&frame.key, frame.span));
            }
            let function = self
                .flat
                .functions
                .get(&frame.key.function)
                .ok_or_else(|| {
                    ToDaeError::unresolved_reference(frame.key.function.as_str(), frame.span)
                })?;
            let result = resolve_certificate(
                self.flat,
                function,
                frame.key.clone(),
                frame.span,
                &self.analysis,
            );
            let certificate = match result {
                Ok(certificate) => certificate,
                Err(CertificateError::Invalid(error)) => return Err(error),
                Err(CertificateError::NeedResult(key, span))
                    if frame.key == key || ancestors.iter().any(|ancestor| ancestor.key == key) =>
                {
                    return Err(ToDaeError::unsupported_flat(
                        "function result shape",
                        format!(
                            "`{}` depends on its own unresolved record result",
                            key.function
                        ),
                        span,
                    ));
                }
                Err(CertificateError::NeedResult(key, span)) => {
                    ancestors.push(std::mem::replace(
                        &mut frame,
                        PendingCertificate {
                            key,
                            span,
                            dependencies: Vec::new(),
                        },
                    ));
                    continue;
                }
            };
            let index = self.analysis.certificates.len();
            self.analysis.certificate_by_key.insert(frame.key, index);
            self.analysis.certificates.push(certificate);
            self.analysis.dependencies.push(frame.dependencies);
            self.chain_depths.push(activation_depth);
            let Some(parent) = ancestors.pop() else {
                return Ok(index);
            };
            frame = parent;
            frame.dependencies.push(index);
            self.pending_bodies.push(PendingBody { index });
        }
    }

    /// Walk every body queued since `mark`, each as the root of its own
    /// depth-first walk, until none remains.
    pub(super) fn drain_pending_bodies(&mut self, mark: usize) -> Result<(), ToDaeError> {
        while self.pending_bodies.len() > mark {
            let Some(PendingBody { index }) = self.pending_bodies.pop() else {
                break;
            };
            let base = std::mem::replace(&mut self.inline_base, self.active_specializations.len());
            let result = self.discover_body(index);
            self.inline_base = base;
            result?;
        }
        Ok(())
    }

    /// Discover the calls the body of specialization `index` reaches, with
    /// `index` as their caller.
    fn discover_body(&mut self, index: usize) -> Result<(), ToDaeError> {
        let flat = self.flat;
        let certificate = &self.analysis.certificates[index];
        let function = &flat.functions[&certificate.key.function];
        let values = Arc::clone(&certificate.values);
        self.active_specializations.push(index);
        let result = self
            .discover_parameter_defaults(function, &values)
            .and_then(|()| self.discover_statements(&function.body, &values, false));
        let completed = self.active_specializations.pop();
        debug_assert_eq!(completed, Some(index));
        result
    }
}

fn specialization_depth_error(key: &FunctionSpecializationKey, span: Span) -> ToDaeError {
    ToDaeError::unsupported_flat(
        "function shape specialization",
        format!(
            "`{}` needs more than {SPECIALIZATION_DEPTH_LIMIT} nested value-proven \
             specializations, which is the bound this analysis admits; no activation in \
             the chain repeated an earlier proven argument",
            key.function
        ),
        span,
    )
}

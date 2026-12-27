// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Import findings belong to individual source elements. Keep the repair
//! alongside the fallback so scripts can triage a partially usable package.
use serde::Serialize;
use std::fmt;

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize)]
#[serde(rename_all = "lowercase")]
pub enum Level {
    Info,
    Warning,
    Error,
}

impl Level {
    pub fn name(self) -> &'static str {
        match self {
            Self::Info => "info",
            Self::Warning => "warning",
            Self::Error => "error",
        }
    }
}

#[derive(Clone, Debug, Serialize)]
pub struct Finding {
    pub level: Level,
    pub code: &'static str,
    pub element: String,
    pub message: String,
    pub repair: String,
}

impl fmt::Display for Finding {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(
            f,
            "{} [{}] {} — {} {}",
            self.level.name(),
            self.code,
            self.element,
            self.message,
            self.repair
        )
    }
}

#[derive(Clone, Default, Debug, Serialize)]
pub struct Report {
    pub findings: Vec<Finding>,
    pub sensor_channels: Vec<crate::sensors::Channel>,
    pub command_joints: Vec<String>,
}

impl Report {
    pub fn note(&mut self, code: &'static str, element: &str, message: impl Into<String>) {
        self.record(Level::Info, code, element, message, "");
    }

    pub fn warn(
        &mut self,
        code: &'static str,
        element: &str,
        message: impl Into<String>,
        repair: impl Into<String>,
    ) {
        self.record(Level::Warning, code, element, message, repair);
    }

    pub fn error(
        &mut self,
        code: &'static str,
        element: &str,
        message: impl Into<String>,
        repair: impl Into<String>,
    ) {
        self.record(Level::Error, code, element, message, repair);
    }

    fn record(
        &mut self,
        level: Level,
        code: &'static str,
        element: &str,
        message: impl Into<String>,
        repair: impl Into<String>,
    ) {
        self.findings.push(Finding {
            level,
            code,
            element: element.into(),
            message: message.into(),
            repair: repair.into(),
        });
    }

    pub fn complete(&self) -> bool {
        self.findings.iter().all(|item| item.level == Level::Info)
    }
    pub fn has_errors(&self) -> bool {
        self.findings.iter().any(|item| item.level == Level::Error)
    }

    pub fn strict(&self) -> anyhow::Result<()> {
        if !self.complete() {
            let items = self
                .findings
                .iter()
                .filter(|x| x.level != Level::Info)
                .map(ToString::to_string)
                .collect::<Vec<_>>();
            anyhow::bail!("Import needs attention\n{}", items.join("\n"));
        }
        Ok(())
    }
}

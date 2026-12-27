// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

fn main() -> anyhow::Result<()> {
    rumoca_import_robot::package::Command::run(rumoca_import_hcdf::import)
}

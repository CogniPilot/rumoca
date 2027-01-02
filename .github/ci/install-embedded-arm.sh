#!/usr/bin/env bash
set -euo pipefail
archive=arm-gnu-toolchain-15.2.rel1-x86_64-arm-none-eabi.tar.xz
curl --fail --location --silent --show-error --retry 3 \
  --output "$RUNNER_TEMP/$archive" \
  "https://developer.arm.com/-/media/Files/downloads/gnu/15.2.rel1/binrel/$archive"
echo "597893282ac8c6ab1a4073977f2362990184599643b4c5ee34870a8215783a16  $RUNNER_TEMP/$archive" |
  sha256sum --check --strict
mkdir -p "$RUNNER_TEMP/arm-toolchain"
tar -xJf "$RUNNER_TEMP/$archive" -C "$RUNNER_TEMP/arm-toolchain" --strip-components=1
rm -f -- "$RUNNER_TEMP/$archive"
echo "ARM_TOOLCHAIN_ROOT=$RUNNER_TEMP/arm-toolchain" >> "$GITHUB_ENV"

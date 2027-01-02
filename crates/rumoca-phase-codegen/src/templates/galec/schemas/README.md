# eFMI 1.0.0 Beta 2 schemas

Verbatim `xml-schema-definitions/` from the Modelica Association
[distribution](https://www.efmi-standard.org/media/resources/eFMI-Standard-1.0.0-Beta-2.zip)
dated 2026-10-07. ZIP SHA-256
`4bf2c9d345abdcb4b561ec0a0df908e48857d8116f6fa088b5a7868fe0ff34fa`.
See LICENSE for the upstream BSD 3-Clause terms. No endorsement is implied.

The container, Algorithm Code and Production Code schema versions remain
0.11.0, 0.14.0 and 0.17.0. The AC schema still requires exactly three
Function elements. Sections 3.4 and 4.1.3 require all six. Rumoca emits
six and ships the original schemas. Official AC validation therefore fails.
See SPEC_0034 GAL-021 before using these artifacts.

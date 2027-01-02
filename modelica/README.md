# Modelica library and packs

Open the [Modelica reference](https://cognipilot.github.io/rumoca/library/reference.html) and choose `main` or a release tag to browse the classes and documentation from that revision.

- [Rumoca](Rumoca/README.md) contains reusable mathematics, interfaces, and simulation components. Try the [linear system example](Rumoca/README.md#use-it) with just the CLI.
- [RumPakStd](packs/RumPakStd/README.md) contains the standard worlds, entities, systems, and shared resources.
- [RumPakCities](packs/RumPakCities/README.md) adds city scenes and depends on the Standard Pack.

For a checkout, use the [assembly instructions](packs/RumPakStd/README.md#build-from-the-checkout).
The assembled directory places each top-level package beside `Rumoca/`.
Pass that directory to `--source-root` so imports resolve by package name.

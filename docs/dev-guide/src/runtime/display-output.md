# Drawing cockpit instruments without a 3D scene

The F-16 uses the [Rumoca GUI flight widgets](../../../../modelica/Rumoca/GUI/Flight.mo)
and its [Modelica panel definition](../../../../modelica/packs/RumPakStd/Entities/F16/FlightDeck.mo).
Change page order, button commands, legends, units, scales, warnings,
colors and head-relative cues there. The mesh provides the mounting
surfaces and contact points.

## Generate the layout

From the repository root run

```sh
cargo lab-codegen --entity F16
cargo lab-codegen --entity F16 --check
```

The generator flattens the Modelica description, checks the identifiers,
surface indices and button positions, then generates the panel data for
the shared Rust painter and the browser adapter. The painter implements
widget behavior, state transitions, text strokes and rasterization.
The browser uses a WebAssembly build of the painter. Bevy calls it
directly. Neither renderer needs to parse Modelica at frame time.

The helmet overlay uses the same layout in the framebuffer and the
browser. The host supplies head orientation, a projected list of visible
game contacts and the area reserved for menus. The browser draws the
resulting strokes on a transparent canvas to avoid copying the whole
viewport every frame. The combiner stays on the glass as the view turns.

## Run the display-only example

The example uses the same Cargo build script as the desktop application. After compilation the executable needs no runtime assets or network connection.

```sh
cargo build --locked --manifest-path crates/rumoca-lab/Cargo.toml --no-default-features \
  --example deck_framebuffer --target-dir target/view-examples
display=target/view-examples/debug/examples/deck_framebuffer
"$display"
"$display" --keys
printf 'airspeed=57 altitudeMSL=836 hudHeading=9.8 brakeCommand=1\n' |
  "$display" HUDDisplay rgba > /tmp/hud.rgba
printf 'fuelRemaining=1294 press=4\nfuelRemaining=1290\n' |
  "$display" LeftDisplay rgb565 > /tmp/fuel.rgb565
printf 'airspeed=147 altitudeMSL=830 headHeading=275 headOffset=40 contact=other,0.4,0.3,1,1210\n' |
  "$display" Helmet rgba > /tmp/visor.rgba
```

With no arguments the example prints each surface name and pixel
dimensions. Pass one surface name to open a stream. Each newline on stdin
commits one frame. The process writes one uncompressed image to stdout
in row order, top left first, with no file header or row padding.

- Supply a fresh set of finite `name=value` pairs per line. Use the
  [Controls.mo](../../../../modelica/packs/RumPakStd/Entities/F16/Controls.mo)
  signal names and simulation units. Missing instrument values default
  to zero. `distance` is the distance to the chart origin in metres.
- Repeat `press=N` to press indexed keys in order. Page and editor state
  persist across lines. `--keys` lists the button labels. The example
  discards commands leaving the panel.
- For `Helmet`, include speed and altitude for the flight reference.
  `headHeading` and `headOffset` are degrees. Each `contact` includes a
  game symbol (`friendly`, `other`, `tracking` or `locked`), projected
  X, Y, W before perspective division and distance in metres. Positive
  X is right and positive Y is up. Only supplied contacts are shown.
- `rgba` gives four bytes per pixel, straight alpha, in sRGB. `rgb565`
  gives two bytes per pixel, little-endian, composited over black.
  In the example above, two 512 × 512 fuel frames occupy 1,048,576 bytes.

## Integrate an embedded Linux display

The [standalone example](../../../../crates/rumoca-lab/examples/deck_framebuffer.rs)
demonstrates the boundaries. Keep one `Deck` across display refreshes,
pass a consistent snapshot to `update`, apply key events once, and call
`render` for each required surface. Reuse the image buffers. For a visor,
call `helmet::Overlay::update` and paint over a framebuffer or consume the
line segments directly. Convert to the device's pixel format last.

The GUI supplies the camera reticle and moving-map symbology. The host
supplies the scene camera image, chart imagery, runway data, physical
controls and display transport. Provide those separately for a complete
installation. The sample draws the instrument layers by themselves.

On a Linux x86-64 development system the same sample frames were rendered
with a native executable and an AArch64 Linux musl build under QEMU.
All seven outputs matched byte for byte in both formats. This example uses
Rust's standard library, allocation and floating-point math. It has no
bare-metal port, timing guarantees or aircraft qualification.

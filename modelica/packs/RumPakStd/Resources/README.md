# Catalog geometry

A catalog pose is a static, metric GLB under the entity's `Resources/Visualization`
directory. Both hosts can display it without a controller. A running system
can replace it with link poses, animation or a simulated rig. The collision
system uses the shapes declared in Modelica.

Regenerate the Ocean poses and the simplified AgiBot from a staged web
simulator with its Ocean assets and AgiBot preview installed. Run from the
repository root with the simulator packages installed.

```sh
node packages/sim/bake-bevy-ocean.mjs "$OCEAN_URL" modelica/packs/RumPakStd "$CHROMIUM" --catalog
```

The gull, submarine, sailboat and marine animal poses use geometry from
[Ocean Web](https://github.com/CogniPilot/ocean_web/tree/abbde1a61cb44de3579c8c23f4d504054557f307)
under Apache 2.0. The manta, shark and whale use models or rigs from
[Quaternius Animated Fish](https://quaternius.com/packs/animatedfish.html)
under CC0 1.0. See the [Ocean Web notices](../../../../packages/sim/viewer/NOTICE-ocean_web)
for details. AgiBot has its own [notice and license](../Entities/AgibotA3Ultra/Resources/Visualization/NOTICE.md).

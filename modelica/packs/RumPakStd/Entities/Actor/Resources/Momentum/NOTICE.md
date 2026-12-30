# Character asset sources

The MHR asset archives are from Meta Platforms, Inc. and affiliates, licensed under Apache License 2.0. Rumoca uses the LOD4 geometry, 45 identity and 72 expression directions, and the Momentum skeleton. The GLB expresses positions in metres and retains the four strongest joint influences per vertex. The Modelica movement, garment fitting and animation code is authored for Rumoca. [MHR v1.2.2 release](https://github.com/facebookresearch/MHR/releases/tag/v1.2.2) · [License](LICENSE.txt)

| Release input | SHA-256 |
|---|---|
| `mhr-assets-v1-common.zip` | `e8fa874ccdaa12a87ee830d5aac84581c68bde6dceb919836d75c39671c05724` |
| `mhr-assets-v1-lod4.zip` | `9e4a0b8e2ad0baf02aff6ed4e8260f9b74e24135d127ddfc4c7d063a280ca06f` |

The skin texture, projected UVs, eyes, eyelashes, eyebrows, six hair meshes, T-shirt, hoodie, jeans and shoes derive from MakeHuman system assets through the CC0 character exports of CharacterCreator. The importer registers the clothing and accessories to the MHR skeleton. [Pinned export directory](https://github.com/kblood/CharacterCreator/tree/e41b9b4368fe923ea2d83e4e635b898ce233d815/output) · [Export license](https://github.com/kblood/CharacterCreator/blob/e41b9b4368fe923ea2d83e4e635b898ce233d815/LICENSE-NOTES.md) · [Artist credits](https://github.com/kblood/CharacterCreator/blob/e41b9b4368fe923ea2d83e4e635b898ce233d815/output/asset_licenses.json)

## Rebuild

Place `lod4.npz` and `rig.npz` from the release in one directory. Run `node packages/lab/authoring/Entities/Actor/build-momentum.mjs EXTRACTED_MHR_NPZ_DIR CHARACTERCREATOR_OUTPUT_DIR` from the repository root with Node.js and unzip on the path. It writes the dressed GLB. To reproduce the native resources, extract `shape_vectors.npy` unchanged from `lod4.npz`. Store `base_shape.npy`, `faces.npy`, `skin_weights.npy`, `skin_indices.npy` from that archive and `joint_names.npy`, `joint_parents.npy`, `inverse_bind_pose.npy` from `rig.npz` as individual entries in `body.npz`.

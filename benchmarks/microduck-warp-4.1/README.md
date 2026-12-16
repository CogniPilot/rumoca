# MicroDuck CUDA prototype versus MuJoCo Warp 4.1.0

The original comparison used Float32 on an RTX 3090 with 1,024 resident
worlds and 24 staged 5 ms steps in free motion. Nine interleaved process
trials measured a median of 18.82 µs per batch step for the prototype and
195.67 µs for MuJoCo Warp Newton. The 10.40× ratio describes this
prototype and replay.

The archive includes the modified generated C, the SM 86 CUDA binary,
the predecessor used as the control, the host replay programs and sources,
the pinned replay data, the original timings and the trajectory traces. It
also includes the Warp reference driver for MuJoCo Warp 4.1.0 and Warp 1.20.1.
The host executable was built on NixOS and requires its CUDA and C++ runtime
libraries. The matching host replay uses the settings below.

```sh
sha256sum --check microduck-warp-4.1-free-10.40x.tar.gz.sha256
tar -xzf microduck-warp-4.1-free-10.40x.tar.gz
cd microduck-newton
candidate=free-producer-finiteness/device
token=$(awk -F'"' '/"token"/{print $4}' "$candidate/ensemble.json")
RUMOCA_FUSED_FREE=1 RUMOCA_POSE_STAGE=1 RUMOCA_SEQUENCE_SIZE=24 \
  free-bounded-clock-sequence/range-replay/replay \
  "$candidate/ensemble.cubin" "$token" 1024 4096 32
```

The same local replay produced 18.73 µs per batch step when the archive was
prepared. See `preserved-prototype.json` and the archived
`free-producer-finiteness/paired/summary.json`.
